//! Rename a charter on the native filesystem (`clearhead rename charter`).
//!
//! Core plans the reference rewrites (`plan_charter_rename`); this module
//! owns the native layout: which files a charter owns, where they go under the
//! new alias, and which calendar collections follow. Everything is delivered
//! as one checked effect batch, writes and moves before removals, as archiving
//! is: an interrupted rename leaves a duplicate for `doctor`, never a hole.

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};

use clearhead_core::workspace::resource::{
    Effect, EffectBatch, ExpectedResource, ResourceLocation, ResourcePrecondition, WorkspacePath,
};
use clearhead_core::workspace::{
    CharterRenameError, MarkdownCharter, PRIMARY_ACTIONS_FILE, ReadPlan, ReadScope, WorkspaceError,
    assemble_workspace, charter_collection_from_anchor, plan_charter_rename, plan_workspace_read,
};
use uuid::Uuid;

use super::mounts::assembly_input;
use super::{NativeWorkspaceMounts, deliver, revision};

/// What a rename moves and rewrites, as workspace paths (before the rename).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct CharterRenamePlan {
    /// Files that move, old path to new path.
    pub moves: Vec<(WorkspacePath, WorkspacePath)>,
    /// Files whose text changes, at their old path.
    pub rewrites: Vec<WorkspacePath>,
    /// Calendar collections that move, `plans/<old>` to `plans/<new>`.
    pub collections: Vec<(String, String)>,
}

#[derive(Debug, thiserror::Error)]
pub enum RenameCharterError {
    #[error(transparent)]
    Plan(#[from] CharterRenameError),
    #[error("Cannot rename: {0} already exists")]
    Occupied(WorkspacePath),
    #[error(transparent)]
    Workspace(#[from] WorkspaceError),
}

/// Give `charter` the alias `new_alias`, moving its files and calendar
/// collections and rewriting every reference to it. With `dry_run`, only plan.
pub fn rename_charter(
    workspace_root: &Path,
    charter: Uuid,
    new_alias: &str,
    dry_run: bool,
) -> Result<CharterRenamePlan, RenameCharterError> {
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    let inventory = mounts.inventory()?;
    // References live in archived files too, which an ordinary read skips.
    let mut reads = plan_workspace_read(&inventory, ReadScope::Active);
    let archived = inventory.workspace.files.paths().filter(|path| {
        let path = path.as_str();
        path.starts_with("archive/") && (path.ends_with(".actions") || path.ends_with(".md"))
    });
    reads.workspace = ReadPlan::new(reads.workspace.paths().iter().chain(archived).cloned());
    let evidence = mounts.read(&reads, &inventory)?;
    let input = assembly_input(&mounts, inventory, evidence);

    let rename = plan_charter_rename(&input, charter, new_alias)?;
    let charters = assemble_workspace(&input)?.charters;
    let target = charters
        .iter()
        .find(|candidate| candidate.id == charter)
        .ok_or(CharterRenameError::UnknownCharter(charter))?;

    let present: BTreeSet<&str> = input
        .inventory
        .workspace
        .files
        .paths()
        .map(WorkspacePath::as_str)
        .collect();
    let relocate = Relocation::of(target, new_alias);
    let mut moves = BTreeMap::new();
    let mut collections = Vec::new();
    // Directories the rename moves into, which must hold nothing that stays.
    let mut occupied = Vec::new();
    if let Some(Relocation::Directory { to, .. }) = &relocate {
        occupied.push(to.clone());
    }
    if let Some(relocate) = &relocate {
        for path in &present {
            if let Some(destination) = relocate.destination(path)
                && destination != *path
            {
                moves.insert(path.to_string(), destination);
            }
        }
        for owner in charters.iter() {
            let Some(anchor) = owner.md_file.as_ref().or(owner.actions_file.as_ref()) else {
                continue;
            };
            let anchor = format!("charters/{}", anchor.display());
            let Some(moved) = relocate.destination(&anchor) else {
                continue;
            };
            let from = owner.plans_dir.display().to_string();
            let to = charter_collection_from_anchor(Path::new(
                moved.strip_prefix("charters/").unwrap_or(&moved),
            ))
            .display()
            .to_string();
            if from == to {
                continue;
            }
            let prefix = format!("plans/{from}/");
            // A collection already at the new name is another calendar; never merge.
            occupied.push(format!("plans/{to}/"));
            let mut any = false;
            for path in present.iter().filter(|path| path.starts_with(&prefix)) {
                moves.insert(
                    path.to_string(),
                    format!("plans/{to}/{}", &path[prefix.len()..]),
                );
                any = true;
            }
            if any {
                collections.push((format!("plans/{from}"), format!("plans/{to}")));
            }
        }
    }
    let collision = present.iter().find(|path| {
        !moves.contains_key(**path)
            && (moves.values().any(|destination| destination == **path)
                || occupied.iter().any(|dir| path.starts_with(dir.as_str())))
    });
    if let Some(path) = collision {
        return Err(RenameCharterError::Occupied(workspace_path(path)?));
    }

    let rewritten: BTreeMap<String, String> = rename
        .rewrites
        .into_iter()
        .map(|(path, text)| (path.as_str().to_owned(), text))
        .collect();
    let plan = CharterRenamePlan {
        moves: moves
            .iter()
            .map(|(from, to)| Ok((workspace_path(from)?, workspace_path(to)?)))
            .collect::<Result<_, WorkspaceError>>()?,
        rewrites: rewritten
            .keys()
            .map(|path| workspace_path(path))
            .collect::<Result<_, _>>()?,
        collections,
    };
    if dry_run {
        return Ok(plan);
    }

    let snapshot = &input.reads.workspace.snapshot;
    let expected = |path: &WorkspacePath| -> Result<ExpectedResource, WorkspaceError> {
        let bytes = match snapshot.resource(path) {
            Some(resource) => resource.bytes().to_vec(),
            None => std::fs::read(mounts.data_root().join(path.as_str()))?,
        };
        Ok(ExpectedResource::Revision(revision(&bytes)))
    };
    let location = |path: &WorkspacePath| ResourceLocation::workspace(path.clone());
    let mut effects = Vec::new();
    let mut preconditions = Vec::new();
    for (from, to) in &plan.moves {
        preconditions.push(ResourcePrecondition {
            path: location(from),
            expected: expected(from)?,
        });
        preconditions.push(ResourcePrecondition {
            path: location(to),
            expected: ExpectedResource::Missing,
        });
        match rewritten.get(from.as_str()) {
            Some(text) => {
                effects.push(Effect::Write {
                    path: location(to),
                    bytes: text.clone().into_bytes(),
                });
                effects.push(Effect::Remove {
                    path: location(from),
                });
            }
            None => effects.push(Effect::Move {
                source: location(from),
                destination: location(to),
            }),
        }
    }
    for path in plan
        .rewrites
        .iter()
        .filter(|path| !moves.contains_key(path.as_str()))
    {
        preconditions.push(ResourcePrecondition {
            path: location(path),
            expected: expected(path)?,
        });
        effects.push(Effect::Write {
            path: location(path),
            bytes: rewritten[path.as_str()].clone().into_bytes(),
        });
    }
    let batch = EffectBatch::new(effects, preconditions)
        .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    deliver(&mounts, &batch)?;

    // The moves emptied the old directories; remove them deepest first.
    let emptied: BTreeSet<PathBuf> = plan
        .moves
        .iter()
        .flat_map(|(from, _)| {
            Path::new(from.as_str())
                .ancestors()
                .skip(1)
                .map(Path::to_path_buf)
        })
        .filter(|dir| dir.components().count() > 1)
        .collect();
    for dir in emptied.iter().rev() {
        let _ = std::fs::remove_dir(mounts.data_root().join(dir)); // kept when not empty
    }
    Ok(plan)
}

fn workspace_path(path: &str) -> Result<WorkspacePath, WorkspaceError> {
    WorkspacePath::new(path).map_err(|_| WorkspaceError::InvalidPath(PathBuf::from(path)))
}

/// Where a charter's files go under its new alias.
enum Relocation {
    /// Directory form: everything under `from/` moves to `to/`.
    Directory { from: String, to: String },
    /// Flat form: the files named for the stem take the new stem.
    Flat {
        dir: String,
        from: String,
        to: String,
    },
}

/// The files a flat charter `<stem>` owns, as (prefix, suffix) around the stem.
/// Habits share the ordinary anchor's sidecar (`sidecar_path`), so a habits
/// file has none of its own.
const FLAT_FILES: [(&str, &str); 6] = [
    ("", ".md"),
    ("", ".actions"),
    ("", ".completed.actions"),
    ("", ".habits.actions"),
    (".", ".json"),
    (".", ".completed.json"),
];

impl Relocation {
    /// `None` for the root, whose files keep their reserved names.
    fn of(charter: &MarkdownCharter, alias: &str) -> Option<Self> {
        let anchor = charter.md_file.as_ref().or(charter.actions_file.as_ref())?;
        let name = anchor.file_name()?.to_str()?;
        let parent = anchor.parent().unwrap_or(Path::new(""));
        let primary = name == "README.md" || name == PRIMARY_ACTIONS_FILE;
        if primary && parent.as_os_str().is_empty() {
            return None;
        }
        let in_charters = |dir: &Path| {
            let dir = dir.display().to_string();
            if dir.is_empty() {
                "charters/".to_owned()
            } else {
                format!("charters/{dir}/")
            }
        };
        if primary {
            let owner = parent.parent().unwrap_or(Path::new(""));
            return Some(Self::Directory {
                from: in_charters(parent),
                to: in_charters(&owner.join(alias)),
            });
        }
        let stem = name
            .strip_suffix(".md")
            .or_else(|| name.strip_suffix(".actions"))?;
        Some(Self::Flat {
            dir: in_charters(parent),
            from: stem.to_owned(),
            to: alias.to_owned(),
        })
    }

    fn destination(&self, path: &str) -> Option<String> {
        match self {
            Self::Directory { from, to } => path
                .strip_prefix(from.as_str())
                .map(|rest| format!("{to}{rest}")),
            Self::Flat { dir, from, to } => {
                let name = path.strip_prefix(dir.as_str())?;
                FLAT_FILES.iter().find_map(|(lead, suffix)| {
                    (name == format!("{lead}{from}{suffix}"))
                        .then(|| format!("{dir}{lead}{to}{suffix}"))
                })
            }
        }
    }
}
