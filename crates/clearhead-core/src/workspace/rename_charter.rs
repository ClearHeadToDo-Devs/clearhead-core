//! Renaming a charter: the reference rewrites it needs (=rename-charter).
//!
//! Core decides which bytes change when a charter takes a new alias: its own
//! frontmatter, and every reference that names it, in live, completed and
//! archived files. Moving its files and calendar collection is a native
//! workspace convention, owned by `clearhead_cli`'s `filesystem` module, as
//! archiving is.
//!
//! A reference names the charter when Core's resolver says so against the
//! live workspace: a `*alias` field, a `parent:` field, or a segment of an
//! alias path whose path up to that segment resolves to the charter. The rest
//! of a path need not resolve, so a completed step's reference to an Action
//! that no longer loads is still renamed.

use std::collections::HashMap;
use std::ops::Range;
use std::path::PathBuf;

use uuid::Uuid;

use crate::CharterUpdate;
use crate::domain::DomainModel;
use crate::reference::{
    self, ReferenceOptions, ReferenceSelection, ReferenceTarget, resolve_reference,
};
use crate::workspace::actions::{SourceRange, parse_document};
use crate::workspace::charter::{
    edit_charter_document, frontmatter_has_key, parse_charter, set_frontmatter_field, yaml_string,
};
use crate::workspace::{
    WorkspaceAssemblyInput, WorkspacePath, assemble_workspace, assembled_domain_model,
};

/// The text rewrites a charter rename needs, one per changed resource.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct CharterRename {
    pub rewrites: Vec<(WorkspacePath, String)>,
}

/// Why a charter cannot take the requested alias.
#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum CharterRenameError {
    #[error("No charter has id {0}")]
    UnknownCharter(Uuid),
    #[error("'{alias}' is not an alias: use letters, digits, '_' and '-'")]
    InvalidAlias { alias: String },
    #[error("Charter {holder} already has the alias '{alias}'")]
    AliasTaken { alias: String, holder: Uuid },
    /// A file that may hold references could not be read whole; renaming past
    /// it would leave its references behind.
    #[error("Cannot rename while {path} has syntax errors; run `clearhead doctor`")]
    Unreadable { path: WorkspacePath },
    #[error("{0}")]
    Workspace(String),
}

/// Plan the rewrites that give `charter` the alias `new_alias`.
///
/// Every `.actions` file and every charter document under `charters/` and
/// `archive/` in the input's workspace snapshot is examined; the host decides
/// which files it read.
pub fn plan_charter_rename(
    input: &WorkspaceAssemblyInput,
    charter: Uuid,
    new_alias: &str,
) -> Result<CharterRename, CharterRenameError> {
    if !is_alias(new_alias) {
        return Err(CharterRenameError::InvalidAlias {
            alias: new_alias.to_owned(),
        });
    }
    let read = assemble_workspace(input)
        .map_err(|error| CharterRenameError::Workspace(error.to_string()))?;
    let documents: HashMap<Uuid, PathBuf> = read
        .charters
        .iter()
        .filter_map(|charter| Some((charter.id, charter.md_file.clone()?)))
        .collect();
    let model = assembled_domain_model(read);
    if !model
        .charters
        .iter()
        .any(|candidate| candidate.id == charter)
    {
        return Err(CharterRenameError::UnknownCharter(charter));
    }
    if let Some(holder) = model.charters.iter().find(|candidate| {
        candidate.id != charter
            && candidate
                .alias
                .as_deref()
                .is_some_and(|alias| alias.eq_ignore_ascii_case(new_alias))
    }) {
        return Err(CharterRenameError::AliasTaken {
            alias: new_alias.to_owned(),
            holder: holder.id,
        });
    }

    let own_document = documents
        .get(&charter)
        .map(|path| format!("charters/{}", path.display()));
    let rename = Rename {
        model: &model,
        target: charter,
        alias: new_alias,
    };
    let mut rewrites = Vec::new();
    for resource in input.reads.workspace.snapshot.resources() {
        let path = resource.path();
        let Ok(text) = std::str::from_utf8(resource.bytes()) else {
            continue;
        };
        let name = path.as_str();
        let rewritten = if name.ends_with(".actions") {
            rename
                .actions(text)
                .ok_or_else(|| CharterRenameError::Unreadable { path: path.clone() })?
        } else if name.ends_with(".md")
            && (name.starts_with("charters/") || name.starts_with("archive/"))
        {
            rename.document(
                text,
                own_document.as_deref() == Some(name),
                name == "charters/README.md",
            )
        } else {
            continue;
        };
        if rewritten != text {
            rewrites.push((path.clone(), rewritten));
        }
    }
    Ok(CharterRename { rewrites })
}

/// What `=alias` and `*alias` can write (tree-sitter-actions `identifier`).
fn is_alias(alias: &str) -> bool {
    !alias.is_empty()
        && alias
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_' || byte == b'-')
}

struct Rename<'a> {
    model: &'a DomainModel,
    target: Uuid,
    alias: &'a str,
}

impl Rename<'_> {
    /// The file with every reference to the charter renamed; `None` when the
    /// file has syntax errors, since a reference in the damaged part is unseen.
    fn actions(&self, text: &str) -> Option<String> {
        let document = parse_document(text).ok()?;
        if !document.syntax_errors.is_empty() {
            return None;
        }
        let starts = line_starts(text);
        let mut renamed: Vec<Range<usize>> = Vec::new();
        for source in document.source_map.values() {
            if let Some(range) = source.charter.and_then(|r| span(text, &starts, r)) {
                // The span covers `*alias`.
                let name = range.start + 1..range.end;
                if self.names_charter(&format!("c:{}", &text[name.clone()])) {
                    renamed.push(name);
                }
            }
            for range in source
                .predecessors
                .iter()
                .filter_map(|r| span(text, &starts, *r))
            {
                let at = range.start;
                renamed.extend(
                    self.renamed_segments(&text[range])
                        .into_iter()
                        .map(|segment| segment.start + at..segment.end + at),
                );
            }
        }
        Some(replace(text, renamed, self.alias))
    }

    /// The charter document with its `parent:` renamed when it names the
    /// charter by alias, and its own alias set when it is the charter's and
    /// writes one (always, for the root).
    fn document(&self, text: &str, own: bool, root: bool) -> String {
        let Ok(parsed) = parse_charter(text) else {
            return text.to_owned();
        };
        let mut edited = text.to_owned();
        let parent = parsed.into_charter(Uuid::nil()).parent;
        if parent
            .as_deref()
            .is_some_and(|parent| self.names_by_alias(parent.trim()))
        {
            edited = set_frontmatter_field(&edited, "parent", &yaml_string(self.alias));
        }
        // A charter named only by its file is renamed by the move; the root's
        // name lives in its README, which never moves.
        let written = frontmatter_has_key(text, "alias") || root;
        if own && written {
            let update = CharterUpdate {
                alias: Some(self.alias.to_owned()),
                ..CharterUpdate::default()
            };
            if let Ok(renamed) = edit_charter_document(&edited, &update) {
                edited = renamed;
            }
        }
        edited
    }

    /// Byte ranges, within `reference`, of the path segments naming the charter.
    fn renamed_segments(&self, reference: &str) -> Vec<Range<usize>> {
        let lead = reference.len() - reference.trim_start().len();
        let body = reference.trim();
        let Ok((_, path)) = reference::parse_prefix(body, true) else {
            return Vec::new();
        };
        let path_at = lead + (path.as_ptr() as usize - body.as_ptr() as usize);
        let mut segments = Vec::new();
        let mut offset = 0;
        for segment in path.split('/') {
            if !segment.is_empty() {
                segments.push(offset..offset + segment.len());
            }
            offset += segment.len() + 1;
        }
        let single = segments.len() == 1;
        segments
            .iter()
            .enumerate()
            .filter(|(index, segment)| {
                if single {
                    self.names_charter(body)
                } else if *index == 0 {
                    // A path starts at the root charter (reference.rs resolve_path).
                    matches!(
                        reference::select_reference_where(&self.model.charters, &path[(*segment).clone()], |c| c.is_root()),
                        ReferenceSelection::Unique { index, .. } if self.model.charters[index].id == self.target
                    )
                } else {
                    self.names_charter(&path[..segment.end])
                }
            })
            .map(|(_, segment)| segment.start + path_at..segment.end + path_at)
            .collect()
    }

    fn names_charter(&self, reference: &str) -> bool {
        // A UUID reference names the charter by id, which a rename keeps.
        let by_id = reference::parse_prefix(reference.trim(), true)
            .is_ok_and(|(_, rest)| rest.starts_with('#') || rest.starts_with("urn:"));
        !by_id
            && resolve_reference(self.model, reference, &ReferenceOptions::default())
                == Ok(ReferenceTarget::Charter(self.target))
    }

    fn names_by_alias(&self, reference: &str) -> bool {
        let current = self
            .model
            .charters
            .iter()
            .find(|charter| charter.id == self.target)
            .and_then(|charter| charter.alias.as_deref());
        let unquoted = reference.trim_matches(['"', '\'']);
        current.is_some_and(|alias| alias.eq_ignore_ascii_case(unquoted))
            && reference::resolve_frontmatter_reference(&self.model.charters, unquoted)
                .is_some_and(|charter| charter.id == self.target)
    }
}

fn line_starts(text: &str) -> Vec<usize> {
    std::iter::once(0)
        .chain(text.match_indices('\n').map(|(at, _)| at + 1))
        .collect()
}

fn span(text: &str, starts: &[usize], range: SourceRange) -> Option<Range<usize>> {
    let start = starts.get(range.start_row)? + range.start_col;
    let end = starts.get(range.end_row)? + range.end_col;
    (start <= end && text.is_char_boundary(start) && text.is_char_boundary(end))
        .then_some(start..end)
}

/// `text` with every range replaced by `with`; ranges never overlap.
fn replace(text: &str, mut ranges: Vec<Range<usize>>, with: &str) -> String {
    ranges.sort_by_key(|range| std::cmp::Reverse(range.start));
    ranges.dedup();
    let mut out = text.to_owned();
    for range in ranges {
        out.replace_range(range, with);
    }
    out
}
