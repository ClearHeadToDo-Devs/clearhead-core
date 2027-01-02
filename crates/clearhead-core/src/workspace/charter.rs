//! Charter parsing and formatting.
//!
//! Charters are markdown files with optional YAML frontmatter that define
//! high-level directives organizing plans under a shared purpose.
//!
//! Format:
//! ```text
//! ---
//! id: <uuid>
//! alias: health
//! parent: lifestyle
//! objectives:
//!   - lose-weight
//! ---
//! # Health & Fitness
//!
//! Description of the charter goes here.
//! ```

use serde::Deserialize;
use std::path::PathBuf;
use uuid::Uuid;

use crate::domain::update::CharterUpdate;
use crate::domain::{Charter, CharterBase, CharterState, PredecessorRef};
use crate::workspace::actions::repository::SourcedAction;
use crate::workspace::calendar::ics::ICSPlan;
use crate::workspace::markdown;

/// Where a loaded charter's `id` came from.
///
/// Only a [`Document`](Self::Document) id is a published charter fact; every
/// other source is an in-process join key that serializers must not leak
/// (clearhead-core docs/DECISIONS.md Decision 1).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CharterIdSource {
    /// Declared in the charter document's frontmatter.
    Document,
    /// Adopted from the actions sidecar because the document declares none.
    Sidecar,
    /// Minted by the shell for this load only; differs on every load.
    Ephemeral,
    /// Not read from any document: the name-hashed id of an implicit
    /// charter, or an id carried in by converting a domain [`Charter`].
    Derived,
}

/// A charter as it exists in the workspace — carries file paths alongside domain data.
///
/// Use `From<MarkdownCharter> for Charter` to obtain a pure domain object.
#[derive(Debug, Clone)]
pub struct MarkdownCharter {
    pub id: Uuid,
    pub id_source: CharterIdSource,
    pub title: String,
    pub description: Option<String>,
    pub alias: Option<String>,
    pub parent: Option<String>,
    pub objectives: Option<Vec<String>>,
    /// Lifecycle state parsed from the charter `.md` frontmatter.
    /// `None` means the state has not been explicitly set (treated as `New`).
    pub state: Option<CharterState>,
    /// Conditions every Action it holds carries (charters.md `base`).
    pub base: Option<CharterBase>,
    /// What the charter itself waits on (charters.md `predecessors`).
    pub predecessors: Vec<PredecessorRef>,
    pub plans: Vec<ICSPlan>,
    pub actions: Vec<SourcedAction>,
    pub habits: Vec<crate::domain::Habit>,
    pub habits_file: Option<PathBuf>,
    pub habit_sources: std::collections::HashMap<Uuid, crate::workspace::actions::SourceMetadata>,

    pub md_file: Option<PathBuf>,
    pub actions_file: Option<PathBuf>,
    /// Calendar collection relative to the plans root: the id the charter's
    /// document declares (workspace.md, Plans), so a rename or move never
    /// changes it. `None` for any other id, which is not a published fact
    /// (Decision 1): such a charter owns no collection. The directory need
    /// not exist.
    pub plans_dir: Option<PathBuf>,
}

impl From<MarkdownCharter> for Charter {
    fn from(mc: MarkdownCharter) -> Charter {
        Charter {
            id: mc.id,
            title: mc.title,
            description: mc.description,
            alias: mc.alias,
            parent: mc.parent,
            objectives: mc.objectives,
            state: mc.state,
            base: mc.base,
            predecessors: mc.predecessors,
            habits: mc.habits,
            plans: mc.plans.into_iter().map(|ip| ip.plan).collect(),
            actions: mc.actions.into_iter().map(|sa| sa.action).collect(),
        }
    }
}

impl From<Charter> for MarkdownCharter {
    fn from(c: Charter) -> MarkdownCharter {
        MarkdownCharter {
            id: c.id,
            habits: c.habits,
            habits_file: None,
            habit_sources: Default::default(),
            id_source: CharterIdSource::Derived,
            title: c.title,
            description: c.description,
            alias: c.alias,
            parent: c.parent,
            objectives: c.objectives,
            state: c.state,
            base: c.base,
            predecessors: c.predecessors,
            plans: c
                .plans
                .into_iter()
                .map(|plan| ICSPlan {
                    path: PathBuf::new(),
                    plan,
                    component_kind: crate::config::PlanComponentKind::default(),
                    schedule_end: None,
                    planned: None,
                    start_zone: None,
                    end_zone: None,
                    task_fields: None,
                })
                .collect(),
            actions: c
                .actions
                .into_iter()
                .map(|action| SourcedAction {
                    action,
                    source_metadata: None,
                })
                .collect(),
            md_file: None,
            actions_file: None,
            plans_dir: None,
        }
    }
}

/// Namespace UUID for deterministic charter IDs (v5).
const CHARTER_NS: Uuid = Uuid::from_bytes([
    0x63, 0x68, 0x61, 0x72, 0x74, 0x65, 0x72, 0x2d, 0x6e, 0x73, 0x2d, 0x75, 0x75, 0x69, 0x64, 0x00,
]);

/// Internal frontmatter representation.
#[derive(Deserialize, Default)]
struct CharterFrontmatter {
    id: Option<Uuid>,
    title: Option<String>,
    alias: Option<String>,
    parent: Option<String>,
    objectives: Option<Vec<String>>,
    state: Option<CharterState>,
    base: Option<BaseFrontmatter>,
    predecessors: Option<Vec<String>>,
}

/// Frontmatter `base`: two keys, the rest reserved (charters.md). Values are
/// read as their text, as the DSL writes them, whatever type YAML would give.
#[derive(Deserialize, Default)]
#[serde(deny_unknown_fields, rename_all = "camelCase")]
struct BaseFrontmatter {
    due_date_time: Option<String>,
    predecessors: Option<Vec<String>>,
}

fn predecessor_refs(raw: Vec<String>) -> Vec<PredecessorRef> {
    raw.into_iter()
        .map(|raw_ref| PredecessorRef {
            resolved_uuid: Uuid::parse_str(raw_ref.trim()).ok(),
            raw_ref,
        })
        .collect()
}

impl BaseFrontmatter {
    fn into_base(self) -> Result<CharterBase, String> {
        let due_date = self
            .due_date_time
            .map(|text| {
                text.parse()
                    .map_err(|error| format!("Invalid charter base dueDateTime '{text}': {error}"))
            })
            .transpose()?;
        Ok(CharterBase {
            due_date,
            predecessors: predecessor_refs(self.predecessors.unwrap_or_default()),
        })
    }
}

/// A charter document as it is written on disk: the frontmatter plus the
/// resolved title and body description, with an OPTIONAL id (I2).
///
/// A person may not have written an `id` yet, so the document view must not
/// mint one. Strictness increases only at the conversion into the domain
/// [`Charter`], which takes the id as an argument supplied by the shell —
/// Core never reads a clock or RNG here.
#[derive(Debug, Clone)]
pub struct CharterDocument {
    pub id: Option<Uuid>,
    pub title: String,
    pub description: Option<String>,
    pub alias: Option<String>,
    pub parent: Option<String>,
    pub objectives: Option<Vec<String>>,
    pub state: Option<CharterState>,
    pub base: Option<CharterBase>,
    pub predecessors: Vec<PredecessorRef>,
}

impl CharterDocument {
    /// Convert into a domain [`Charter`], using `fallback_id` when the document
    /// declares none (I2, I3).
    ///
    /// A declared frontmatter id always wins; otherwise the fallback is the
    /// *ephemeral* id the shell minted for this load. It is never persisted by
    /// a read, and never derived from a title or path.
    pub fn into_charter(self, fallback_id: Uuid) -> Charter {
        Charter {
            id: self.id.unwrap_or(fallback_id),
            title: self.title,
            description: self.description,
            alias: self.alias,
            parent: self.parent,
            objectives: self.objectives,
            state: self.state,
            base: self.base,
            predecessors: self.predecessors,
            habits: vec![],
            plans: vec![],
            actions: vec![],
        }
    }
}

/// Parse a [`CharterDocument`] from markdown content with optional YAML frontmatter.
///
/// Title resolution order:
/// 1. `title` field in frontmatter
/// 2. First H1 header (`# ...`)
/// 3. Error
///
/// The document's `id` is whatever the frontmatter declares — `None` when a
/// person has not written one. Identity is never minted here and never
/// recomputed from mutable content (specifications/workspace.md, Concept
/// Identity): a title-derived id would silently change on every retitle and
/// orphan the references to it. Callers convert with
/// [`CharterDocument::into_charter`], supplying an id for the missing case; the
/// workspace loader then adopts a `charter.id` recorded in the sidecar when the
/// document declares none.
pub fn parse_charter(content: &str) -> Result<CharterDocument, String> {
    let (frontmatter, body) = split_frontmatter(content);

    let fm: CharterFrontmatter = match frontmatter {
        Some(yaml) => serde_yaml_ng::from_str(yaml)
            .map_err(|e| format!("Invalid charter frontmatter: {}", e))?,
        None => CharterFrontmatter::default(),
    };

    let (h1_title, description) = extract_title_and_description(body);

    let title = fm.title.or(h1_title).ok_or_else(|| {
        "Charter must have a title (frontmatter `title` or H1 header)".to_string()
    })?;

    Ok(CharterDocument {
        id: fm.id,
        title,
        description,
        alias: fm.alias,
        parent: fm.parent,
        objectives: fm.objectives,
        state: fm.state,
        base: fm.base.map(BaseFrontmatter::into_base).transpose()?,
        predecessors: predecessor_refs(fm.predecessors.unwrap_or_default()),
    })
}

/// Read a charter's declared frontmatter `id` without minting one.
///
/// Returns `None` when no `id` is declared, so a caller can tell a persisted
/// identity apart from the shell-supplied ephemeral fallback. [`parse_charter`]
/// exposes the same declared id as part of its [`CharterDocument`]; this helper
/// exists for callers that only need the id and never the rest of the document.
pub fn charter_frontmatter_id(content: &str) -> Result<Option<Uuid>, String> {
    match split_frontmatter(content).0 {
        Some(yaml) => serde_yaml_ng::from_str::<CharterFrontmatter>(yaml)
            .map(|fm| fm.id)
            .map_err(|e| format!("Invalid charter frontmatter: {}", e)),
        None => Ok(None),
    }
}

/// The argument that names a charter in a command a person will paste: its
/// alias when it has one the shell cannot reinterpret, else its stable
/// `urn:uuid:` form.
pub fn charter_reference(id: Uuid, alias: Option<&str>) -> String {
    match alias {
        Some(alias)
            if !alias.is_empty()
                && alias
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-') =>
        {
            alias.to_owned()
        }
        _ => format!("urn:uuid:{id}"),
    }
}

/// Create a minimal implicit charter from a name.
///
/// Uses a deterministic v5 UUID so the same name always produces the same ID.
pub fn implicit_charter(name: &str) -> Charter {
    Charter {
        id: Uuid::new_v5(&CHARTER_NS, name.as_bytes()),
        title: name.to_string(),
        description: None,
        alias: Some(name.to_string()),
        parent: None,
        objectives: None,
        state: None,
        base: None,
        predecessors: Vec::new(),
        habits: vec![],
        plans: vec![],
        actions: vec![],
    }
}

/// A reference as a YAML scalar: `#` opens a comment, so it is quoted.
fn yaml_scalar(text: &str) -> String {
    if text.starts_with('#') {
        format!("\"{text}\"")
    } else {
        text.to_owned()
    }
}

/// Render a charter back to markdown with YAML frontmatter.
pub fn format_charter(charter: &Charter) -> String {
    let mut out = String::new();

    // Frontmatter
    out.push_str("---\n");
    out.push_str(&format!("id: {}\n", charter.id));
    if let Some(ref alias) = charter.alias {
        out.push_str(&format!("alias: {}\n", alias));
    }
    if let Some(ref parent) = charter.parent {
        out.push_str(&format!("parent: {}\n", parent));
    }
    if let Some(ref objectives) = charter.objectives {
        out.push_str("objectives:\n");
        for obj in objectives {
            out.push_str(&format!("  - {}\n", obj));
        }
    }
    if let Some(ref state) = charter.state {
        out.push_str(&format!("state: {}\n", state));
    }
    if !charter.predecessors.is_empty() {
        out.push_str("predecessors:\n");
        for predecessor in &charter.predecessors {
            out.push_str(&format!("  - {}\n", yaml_scalar(&predecessor.raw_ref)));
        }
    }
    if let Some(base) = &charter.base {
        out.push_str("base:\n");
        if let Some(due) = &base.due_date {
            out.push_str(&format!("  dueDateTime: {due}\n"));
        }
        if !base.predecessors.is_empty() {
            out.push_str("  predecessors:\n");
            for predecessor in &base.predecessors {
                out.push_str(&format!("    - {}\n", yaml_scalar(&predecessor.raw_ref)));
            }
        }
    }
    out.push_str("---\n");

    // Title
    out.push_str(&format!("# {}\n", charter.title));

    // Description
    if let Some(ref desc) = charter.description {
        out.push('\n');
        out.push_str(desc);
        if !desc.ends_with('\n') {
            out.push('\n');
        }
    }

    out
}

/// Apply charter metadata edits directly to the source document.
///
/// This preserves every byte outside the touched frontmatter field or title
/// line, including unmodeled frontmatter. Missing fields are inserted without
/// inventing an `id`; document creation is the caller's responsibility.
pub fn edit_charter_document(content: &str, update: &CharterUpdate) -> Result<String, String> {
    // Validate the source before attempting surgical edits.
    parse_charter(content)?;

    let mut edited = content.to_string();
    if let Some(alias) = &update.alias {
        edited = set_frontmatter_field(&edited, "alias", &yaml_string(alias));
    }
    if let Some(state) = update.state {
        edited = set_frontmatter_field(&edited, "state", &state.to_string());
    }
    if let Some(title) = &update.title {
        if frontmatter_has_key(&edited, "title") {
            edited = set_frontmatter_field(&edited, "title", &yaml_string(title));
            // Keep a present display heading aligned with the authoritative
            // frontmatter title; a title-only document need not grow an H1.
            if let Some(with_heading) = replace_h1_title_if_present(&edited, title) {
                edited = with_heading;
            }
        } else {
            edited = replace_h1_title(&edited, title)?;
        }
    }

    // Ensure the edited document still satisfies the charter codec.
    parse_charter(&edited)?;
    Ok(edited)
}

pub(crate) fn yaml_string(value: &str) -> String {
    serde_yaml_ng::to_string(value)
        .expect("serializing a string as YAML cannot fail")
        .trim_end()
        .to_string()
}

fn line_spans(content: &str) -> Vec<(usize, usize, usize)> {
    let mut offset = 0;
    content
        .split_inclusive('\n')
        .map(|line| {
            let start = offset;
            offset += line.len();
            let text_end = offset - usize::from(line.ends_with('\n'));
            let text_end = text_end
                - usize::from(content.as_bytes().get(text_end.wrapping_sub(1)) == Some(&b'\r'));
            (start, text_end, offset)
        })
        .collect()
}

fn frontmatter_span(content: &str) -> Option<(usize, usize)> {
    let spans = line_spans(content);
    let first = spans.first()?;
    if &content[first.0..first.1] != "---" {
        return None;
    }
    spans
        .iter()
        .skip(1)
        .find(|span| &content[span.0..span.1] == "---")
        .map(|closing| (first.2, closing.0))
}

pub(crate) fn frontmatter_has_key(content: &str, key: &str) -> bool {
    let Some((start, end)) = frontmatter_span(content) else {
        return false;
    };
    line_spans(content).into_iter().any(|span| {
        span.0 >= start
            && span.0 < end
            && content[span.0..span.1]
                .strip_prefix(key)
                .is_some_and(|rest| rest.starts_with(':'))
    })
}

pub(crate) fn set_frontmatter_field(content: &str, key: &str, value: &str) -> String {
    let newline = if content.contains("\r\n") {
        "\r\n"
    } else {
        "\n"
    };
    let replacement = format!("{key}: {value}");

    let Some((start, end)) = frontmatter_span(content) else {
        return format!("---{newline}{replacement}{newline}---{newline}{content}");
    };
    if let Some(span) = line_spans(content).into_iter().find(|span| {
        span.0 >= start
            && span.0 < end
            && content[span.0..span.1]
                .strip_prefix(key)
                .is_some_and(|rest| rest.starts_with(':'))
    }) {
        return format!(
            "{}{}{}",
            &content[..span.0],
            replacement,
            &content[span.1..]
        );
    }

    format!(
        "{}{}{newline}{}",
        &content[..end],
        replacement,
        &content[end..]
    )
}

fn h1_span(content: &str) -> Option<(usize, usize, usize)> {
    let body_start = frontmatter_span(content).map_or(0, |(_, end)| {
        line_spans(content)
            .into_iter()
            .find(|span| span.0 == end)
            .map_or(end, |span| span.2)
    });
    line_spans(content)
        .into_iter()
        .find(|span| span.0 >= body_start && content[span.0..span.1].starts_with("# "))
}

fn replace_h1_title_if_present(content: &str, title: &str) -> Option<String> {
    let span = h1_span(content)?;
    Some(format!(
        "{}# {}{}",
        &content[..span.0],
        title,
        &content[span.1..]
    ))
}

fn replace_h1_title(content: &str, title: &str) -> Result<String, String> {
    replace_h1_title_if_present(content, title)
        .ok_or_else(|| "Charter must have an H1 title to update".to_string())
}

/// The charter's Log section: a level-2 heading reading `Log`, in any case.
pub(super) fn is_log_heading(heading: &markdown::Heading) -> bool {
    heading.level == 2 && heading.text.eq_ignore_ascii_case("Log")
}

/// Split content into optional YAML frontmatter and body.
///
/// Frontmatter must start on line 1 with `---` and close with `---`.
pub(super) fn split_frontmatter(content: &str) -> (Option<&str>, &str) {
    let trimmed = content.trim_start();
    if !trimmed.starts_with("---") {
        return (None, content);
    }

    // Find the opening delimiter end
    let after_first = &trimmed[3..];
    let after_first = after_first.trim_start_matches(['\r', '\n']);

    // Find closing ---
    if let Some(close_pos) = after_first.find("\n---") {
        let yaml = &after_first[..close_pos];
        let rest_start = close_pos + 4; // skip \n---
        let rest = if rest_start < after_first.len() {
            after_first[rest_start..].trim_start_matches(['\r', '\n'])
        } else {
            ""
        };
        (Some(yaml), rest)
    } else {
        // No closing delimiter — treat entire content as body
        (None, content)
    }
}

/// Return true if the markdown frontmatter contains an explicit `parent:` key.
///
/// Parses the YAML block into a raw map to distinguish a present `parent: ~`
/// (explicit null → no parent) from an absent `parent:` key (implicit parenting
/// still applies). Called by the workspace loader to decide whether path-inferred
/// parent hints should be suppressed for this charter.
pub(crate) fn frontmatter_has_parent_key(content: &str) -> bool {
    let (frontmatter, _) = split_frontmatter(content);
    frontmatter
        .and_then(|yaml| {
            serde_yaml_ng::from_str::<std::collections::HashMap<String, serde_yaml_ng::Value>>(yaml)
                .ok()
        })
        .map(|map| map.contains_key("parent"))
        .unwrap_or(false)
}

/// Split a charter body into its H1 title and the description after it.
///
/// The title is the H1 only when it opens the body. Without one (the title
/// may come from frontmatter instead), the whole body is the description.
pub(super) fn extract_title_and_description(body: &str) -> (Option<String>, Option<String>) {
    let title = markdown::headings(body)
        .into_iter()
        .next()
        .filter(|heading| heading.level == 1 && body[..heading.range.start].trim().is_empty());
    let rest = title
        .as_ref()
        .map_or(body, |heading| &body[heading.range.end..]);
    let description = rest.trim().replace("\r\n", "\n");
    (
        title.map(|heading| heading.text),
        (!description.is_empty()).then_some(description),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_parse_full_frontmatter() {
        let content = r#"---
id: 01234567-89ab-cdef-0123-456789abcdef
title: Health & Fitness
alias: health
parent: lifestyle
objectives:
  - lose-weight
  - run-marathon
---
# Health & Fitness

Stay healthy and fit through regular exercise and diet.
"#;
        let document = parse_charter(content).unwrap();
        assert_eq!(document.title, "Health & Fitness");
        assert_eq!(
            document.id,
            Some(Uuid::parse_str("01234567-89ab-cdef-0123-456789abcdef").unwrap())
        );
        assert_eq!(document.alias, Some("health".to_string()));
        assert_eq!(document.parent, Some("lifestyle".to_string()));
        assert_eq!(
            document.objectives,
            Some(vec!["lose-weight".to_string(), "run-marathon".to_string()])
        );
        assert_eq!(
            document.description,
            Some("Stay healthy and fit through regular exercise and diet.".to_string())
        );
    }

    #[test]
    fn test_parse_no_frontmatter() {
        let content = "# My Project\n\nThis is a project charter.\n";
        let document = parse_charter(content).unwrap();
        assert_eq!(document.title, "My Project");
        assert_eq!(
            document.description,
            Some("This is a project charter.".to_string())
        );
        // No declared id: parse never mints one (deterministic), so the id is
        // simply absent until the shell supplies one at conversion time.
        assert_eq!(document.id, None);
        assert_eq!(parse_charter(content).unwrap().id, None);
    }

    #[test]
    fn test_declared_id_survives_a_retitle() {
        let declared = "---\nid: 01234567-89ab-cdef-0123-456789abcdef\n---\n# Original\n";
        let retitled = "---\nid: 01234567-89ab-cdef-0123-456789abcdef\n---\n# Renamed\n";
        assert_eq!(
            parse_charter(declared).unwrap().id,
            parse_charter(retitled).unwrap().id
        );
    }

    #[test]
    fn test_parse_title_from_frontmatter_overrides_h1() {
        let content = "---\ntitle: Official Title\n---\n# Markdown Title\n";
        let charter = parse_charter(content).unwrap();
        assert_eq!(charter.title, "Official Title");
    }

    #[test]
    fn test_parse_missing_title_errors() {
        let content = "Some random text without a heading.\n";
        let result = parse_charter(content);
        assert!(result.is_err());
        assert!(result.unwrap_err().contains("title"));
    }

    #[test]
    fn test_implicit_charter() {
        let charter = implicit_charter("health");
        assert_eq!(charter.title, "health");
        assert!(charter.description.is_none());
        assert_eq!(charter.alias.unwrap(), "health");
    }

    #[test]
    fn test_deterministic_uuid_stability() {
        let c1 = implicit_charter("health");
        let c2 = implicit_charter("health");
        assert_eq!(c1.id, c2.id);

        let c3 = implicit_charter("work");
        assert_ne!(c1.id, c3.id);
    }

    #[test]
    fn test_format_charter_round_trip() {
        let charter = Charter {
            base: None,
            predecessors: vec![],
            id: Uuid::new_v5(&CHARTER_NS, b"Test"),
            title: "Test".to_string(),
            description: Some("A test charter.".to_string()),
            alias: Some("test".to_string()),
            parent: None,
            objectives: Some(vec!["obj1".to_string()]),
            habits: vec![],
            state: None,
            plans: vec![],
            actions: vec![],
        };

        let formatted = format_charter(&charter);
        let parsed = parse_charter(&formatted).unwrap();

        assert_eq!(parsed.id, Some(charter.id));
        assert_eq!(parsed.title, charter.title);
        assert_eq!(parsed.description, charter.description);
        assert_eq!(parsed.alias, charter.alias);
        assert_eq!(parsed.objectives, charter.objectives);
    }

    #[test]
    fn test_parse_h1_only_no_description() {
        let content = "# Just a Title\n";
        let charter = parse_charter(content).unwrap();
        assert_eq!(charter.title, "Just a Title");
        assert!(charter.description.is_none());
    }

    #[test]
    fn test_parse_never_mints_an_id() {
        // An id-less document parses to `None` every time — deterministic, no
        // clock or RNG in core. The shell supplies the ephemeral id at
        // conversion time instead.
        let content = "# My Project\n\nBody.\n";
        assert_eq!(parse_charter(content).unwrap().id, None);
        assert_eq!(parse_charter(content).unwrap().id, None);
    }

    #[test]
    fn test_undeclared_id_gets_the_supplied_id() {
        let content = "# My Project\n";
        let supplied = Uuid::now_v7();
        let document = parse_charter(content).unwrap();
        assert_eq!(document.id, None);
        assert_eq!(document.into_charter(supplied).id, supplied);
    }

    #[test]
    fn test_declared_id_wins_over_supplied() {
        let declared = Uuid::parse_str("01234567-89ab-cdef-0123-456789abcdef").unwrap();
        let content = "---\nid: 01234567-89ab-cdef-0123-456789abcdef\n---\n# T\n";
        let document = parse_charter(content).unwrap();
        assert_eq!(document.id, Some(declared));
        assert_eq!(document.into_charter(Uuid::now_v7()).id, declared);
    }

    #[test]
    fn surgical_edit_preserves_unknown_frontmatter_and_does_not_mint_id() {
        let source = "---\ndefaults:\n  context: work\nalias: old\n---\n# Old title\n\nBody.\n";
        let edited = edit_charter_document(
            source,
            &CharterUpdate {
                title: Some("New title".to_string()),
                alias: Some("new".to_string()),
                state: Some(CharterState::Closed),
            },
        )
        .unwrap();

        assert!(edited.contains("defaults:\n  context: work\n"));
        assert!(edited.contains("alias: new\n"));
        assert!(edited.contains("state: Closed\n"));
        assert!(edited.contains("# New title\n\nBody.\n"));
        assert!(!edited.contains("id:"));
    }

    #[test]
    fn surgical_edit_updates_a_frontmatter_title_in_place() {
        let source = "---\ntitle: Old title\ncustom: keep\n---\n# Display heading\n";
        let edited = edit_charter_document(
            source,
            &CharterUpdate {
                title: Some("New: title".to_string()),
                ..Default::default()
            },
        )
        .unwrap();

        assert!(edited.contains("title: 'New: title'\n"));
        assert!(edited.contains("custom: keep\n"));
        assert!(edited.contains("# New: title\n"));
    }

    #[test]
    fn frontmatter_title_keeps_the_body_as_description() {
        // specifications/charters.md's own example.
        let doc = parse_charter(
            "---\ntitle: charter example\n---\nhere is a small charter description\n",
        )
        .unwrap();
        assert_eq!(doc.title, "charter example");
        assert_eq!(
            doc.description.as_deref(),
            Some("here is a small charter description")
        );
    }

    #[test]
    fn h1_title_survives_whitespace_after_the_frontmatter_fence() {
        let doc = parse_charter(
            "---\nid: 019f5854-ba57-7027-b7e7-91f8c4790294\n--- \n# Work `now`\nbody\n",
        )
        .unwrap();
        assert_eq!(doc.title, "Work `now`");
        assert_eq!(doc.description.as_deref(), Some("body"));
    }

    #[test]
    fn base_reads_a_window_and_waits_as_written() {
        let source = "---\nalias: party\nbase:\n  dueDateTime: 2026-12-20\n  predecessors: [c:venue, 01951111-0000-7000-8000-000000000001]\n---\n# Party\n";
        let base = parse_charter(source).unwrap().base.unwrap();
        assert_eq!(base.due_date.unwrap().to_string(), "2026-12-20");
        assert_eq!(base.predecessors[0].raw_ref, "c:venue");
        assert_eq!(base.predecessors[0].resolved_uuid, None);
        assert!(base.predecessors[1].resolved_uuid.is_some());

        let interval = "---\nbase:\n  dueDateTime: 2026-12-01/2026-12-20\n---\n# Party\n";
        let due = parse_charter(interval)
            .unwrap()
            .base
            .unwrap()
            .due_date
            .unwrap();
        assert_eq!(due.to_string(), "2026-12-01/2026-12-20");
    }

    #[test]
    fn base_refuses_reserved_keys_and_bad_windows() {
        let reserved = "---\nbase:\n  priority: 2\n---\n# Party\n";
        assert!(parse_charter(reserved).is_err());
        let bad = "---\nbase:\n  dueDateTime: someday\n---\n# Party\n";
        assert!(parse_charter(bad).unwrap_err().contains("base dueDateTime"));
    }

    #[test]
    fn format_charter_writes_base_back() {
        let source = "---\nid: 01951111-0000-7000-8000-0000000000aa\nalias: party\nbase:\n  dueDateTime: 2026-12-01/2026-12-20\n  predecessors: [c:venue]\n---\n# Party\n";
        let charter = parse_charter(source).unwrap().into_charter(Uuid::nil());
        let written = format_charter(&charter);
        assert!(written.contains(
            "base:\n  dueDateTime: 2026-12-01/2026-12-20\n  predecessors:\n    - c:venue\n"
        ));
        assert_eq!(parse_charter(&written).unwrap().base, charter.base);
    }
}
