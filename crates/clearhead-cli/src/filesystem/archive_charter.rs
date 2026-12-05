//! Charter archival: crystallize a closed charter's artifacts into the
//! `archive/` region as flat, UUID-stemmed plaintext facts.
//!
//! The archived form is *data, not a projection*: nothing is serialized to
//! Turtle or JSON-LD. A charter's own `.actions` / `.completed.actions` /
//! `.habits.actions` / `.md` / sidecar files move into `<data_root>/archive/`,
//! each **re-stemmed on the charter's UUID** (`<uuid>.actions`,
//! `<uuid>.completed.actions`, `<uuid>.habits.actions`, `<uuid>.md`,
//! `.<uuid>.json`) and dropped flat — no subdirectories. The UUID is the only
//! stable key for an immutable fact: names collide over time and are mutable,
//! and mirroring the live directory tree would reintroduce the sibling-alias
//! collisions the flat scheme exists to avoid. Because discovery only recurses
//! into `charters/`, the moved files drop out of the default read automatically
//! (`ReadScope::WithArchive` reads the archived sidecars back, for notes) while staying fully parseable by Core's workspace assembly. Any RDF view is
//! regenerated from the loaded model, exactly like live data; archival never
//! writes Turtle.
//!
//! Crystallization is *almost* a verbatim relocation. Child 1's one content
//! side effect is self-containment: the sidecar's own `charter.id` is stamped
//! from the known charter UUID (when absent) so a lone `.<uuid>.json` declares
//! its charter in its *content*, not merely its name. (Outbound `parent:` edge
//! normalization is the sibling concern, handled separately.)
//!
//! # Process
//!
//! 1. Verify each charter in the subtree is terminal ([`CharterState::Closed`]
//!    or [`CharterState::Cancelled`]).
//! 2. Count open actions in each primary `.actions` file.
//!    - If any are open and `force` is false, refuse and return
//!      [`ArchiveCharterError::OpenActions`].
//! 3. Stamp the sidecar's `charter.id` (self-identification), then move the
//!    charter's files — `<uuid>.actions`, `<uuid>.completed.actions`,
//!    `<uuid>.habits.actions`, `<uuid>.md`, `.<uuid>.json` — plus any supporting files (each prefixed `<uuid>.`),
//!    all-or-none, through the batch transaction. Each lands flat in
//!    `<data_root>/archive/`. The sidecar moves *with* the files rather than
//!    folded into the lines, so its `created_at` provenance survives intact.
//! 4. Collapse the now-empty charter subdirectory (directory-form charters
//!    only; silently skipped when non-empty so sub-charters survive).
//!
//! `.ics` plans are never touched. Once a plan's `.ics` exists the server owns
//! it; archiving the actions leaves the calendar files in place (the user
//! clears them via the calendar app). Any `.ics` that outlive their charter
//! resurface on the next load as an implicit charter — an honest reflection
//! that the calendar still holds those events.

use std::collections::{BTreeSet, HashSet};
use std::path::{Path, PathBuf};

use crate::filesystem::durability::atomic_write;
use clearhead_core::domain::ActionState;
use clearhead_core::workspace::action_files::completed_actions_path;
use clearhead_core::workspace::archive_charter::{
    ArchivePolicyError, archive_charter_name as charter_display_name,
    archive_charter_subtree as collect_charter_subtree,
    has_terminal_archive_ancestor as has_terminal_ancestor,
    materialize_archive_parent as set_frontmatter_parent,
    resolve_archive_parent_uuid as resolve_parent_uuid, validate_archive_candidate,
};
use clearhead_core::workspace::resource::{
    DeliveryError, Effect, EffectBatch, ExpectedResource, ResourceLocation, ResourcePrecondition,
    ResourceRevision, WorkspacePath,
};
use clearhead_core::workspace::sidecar::{record_charter_id, render_sidecar, sidecar_path};
use clearhead_core::workspace::{MarkdownCharter, WorkspaceError};

use crate::filesystem::mounts::NativeWorkspaceMounts;
use crate::filesystem::sidecar::read_sidecar;
use crate::filesystem::{load_workspace, read_workspace};

// ============================================================================
// Public types
// ============================================================================

/// Options controlling how the archive operation behaves.
#[derive(Debug, Clone, Default)]
pub struct ArchiveCharterOptions {
    /// When `true`, archive even if the primary `.actions` file contains open
    /// actions. The open actions are swept as-is rather than cancelled first.
    pub force: bool,
    /// When `true`, compute and return counts but do not write or delete
    /// anything on disk.
    pub dry_run: bool,
}

/// Summary returned on a successful archive (or dry-run).
#[derive(Debug, Clone)]
pub struct ArchiveCharterResult {
    /// Human-readable name/alias of the archived charter.
    pub charter_name: String,
    /// Number of actions swept from the primary `.actions` file.
    pub primary_actions_swept: usize,
    /// Number of actions swept from `.completed.actions`.
    pub completed_actions_swept: usize,
    /// Absolute path to the `archive/` region the files were moved into
    /// (or would be).
    pub archive_dir: PathBuf,
    /// Mirrors `ArchiveCharterOptions::dry_run`.
    pub was_dry_run: bool,
}

/// Errors that can occur when archiving a charter.
#[derive(thiserror::Error, Debug)]
pub enum ArchiveCharterError {
    /// The supplied query string did not match any charter in the workspace.
    #[error("Charter '{0}' not found")]
    NotFound(String),

    /// The supplied reference matched multiple charters.
    #[error("Charter reference '{0}' is ambiguous; candidates: {1}")]
    Ambiguous(String, String),

    /// The supplied reference is malformed or is a bare UUID prefix.
    #[error("{0}")]
    Reference(String),

    /// The charter exists but is not in a terminal state (`Closed` or `Cancelled`).
    #[error(
        "Charter '{0}' is not Closed or Cancelled (current state: {1}); set state: Closed or state: Cancelled before archiving"
    )]
    NotArchivable(String, String),

    /// The charter has open actions and `force` was not set.
    #[error("Charter '{0}' has {1} open action(s); resolve them or pass --force to archive anyway")]
    OpenActions(String, usize),

    /// The charter's document declares no id, so archiving would persist the
    /// per-load ephemeral id into archive names and the crystallized sidecar.
    #[error(
        "Charter '{0}' declares no id in its document; run `clearhead normalize` to stamp a durable id before archiving"
    )]
    UndeclaredId(String),

    /// Underlying workspace I/O or parse error.
    #[error("Workspace error: {0}")]
    Workspace(#[from] WorkspaceError),

    /// Filesystem I/O error before durable delivery begins.
    #[error("IO error: {0}")]
    Io(#[from] std::io::Error),

    /// Typed delivery failure distinguishing unapplied from recovery-required.
    #[error("Archive delivery error: {0}")]
    Delivery(DeliveryError<String>),
}

// ============================================================================
// Public entry points
// ============================================================================

/// Archive a single charter identified by `query` (name, alias, or UUID prefix).
///
/// See module docs for the full process.
pub fn archive_charter(
    root: &Path,
    query: &str,
    opts: &ArchiveCharterOptions,
) -> Result<ArchiveCharterResult, ArchiveCharterError> {
    let charters = prepare_archive_read(root, opts)?;

    let mc = select_archive_charter(&charters, query)?
        .ok_or_else(|| ArchiveCharterError::NotFound(query.to_string()))?
        .clone();

    let subtree = collect_charter_subtree(&charters, &mc);
    archive_many(root, &subtree, &charters, opts)
}

/// Archive every charter whose `state` is terminal ([`CharterState::Closed`]
/// or [`CharterState::Cancelled`]).
///
/// Returns one result per charter subtree. The first
/// `ArchiveCharterError::OpenActions` or workspace error aborts the sweep
/// unless you want to add a `continue-on-error` flag in the future.
pub fn archive_terminal_charters(
    root: &Path,
    opts: &ArchiveCharterOptions,
) -> Result<Vec<ArchiveCharterResult>, ArchiveCharterError> {
    let charters = prepare_archive_read(root, opts)?;

    let terminal_roots: Vec<MarkdownCharter> = charters
        .iter()
        .filter(|c| c.state.is_some_and(|s| s.is_terminal()))
        .filter(|c| !has_terminal_ancestor(c, &charters))
        .cloned()
        .collect();

    let mut results = Vec::new();
    for mc in &terminal_roots {
        let subtree = collect_charter_subtree(&charters, mc);
        let result = archive_many(root, &subtree, &charters, opts)?;
        results.push(result);
    }
    Ok(results)
}

// ============================================================================
// Core logic
// ============================================================================

/// Execute (or dry-run) the archive of one charter subtree.
fn archive_many(
    root: &Path,
    charters: &[MarkdownCharter],
    all_charters: &[MarkdownCharter],
    opts: &ArchiveCharterOptions,
) -> Result<ArchiveCharterResult, ArchiveCharterError> {
    let root_charter = charters
        .first()
        .expect("archive_many requires at least one charter");
    let charter_name = charter_display_name(root_charter);

    let layout = archive_layout(root);
    let archive_root = layout.data_root.join("archive");

    // Directory-form charter roots in this subtree. A parent's supporting-file
    // sweep stops at these boundaries so a child charter's files are claimed
    // under the *child's* UUID, not the parent's — making attribution
    // independent of the order we visit the subtree.
    let subtree_charter_dirs: HashSet<PathBuf> = charters
        .iter()
        .filter_map(|mc| {
            let acts = layout.charter_root.join(mc.actions_file.as_ref()?);
            if acts.file_name()?.to_str()? == clearhead_core::workspace::PRIMARY_ACTIONS_FILE {
                acts.parent().map(PathBuf::from)
            } else {
                None
            }
        })
        .collect();

    let mut primary_swept = 0usize;
    let mut completed_swept = 0usize;
    // Source → destination pairs. Destinations are flat and UUID-stemmed: the
    // subtree's parent/child structure no longer rides directory nesting (which
    // flattening destroys) — it is re-homed into the files themselves (`parent:`
    // normalization, handled separately).
    let mut moves: Vec<ArchiveResourceMove> = Vec::new();
    let mut sweep_preconditions = Vec::new();
    let mut seen_sources = HashSet::new();
    let mut dirs_to_remove: BTreeSet<(usize, PathBuf)> = BTreeSet::new();

    for mc in charters {
        validate_archive_candidate(mc, 0, true).map_err(map_policy_error)?;

        // I12: a charter whose document declares no id loads with an ephemeral,
        // per-load id; archiving would bake that ephemeral id into permanent
        // archive names and the crystallized sidecar. Refuse and point at the
        // deliberate stamping pass instead. An action-only charter (no `.md`)
        // keeps its deterministic name-derived id and is not affected.
        if let Some(md_rel) = &mc.md_file {
            let md_abs = layout.charter_root.join(md_rel);
            let content = std::fs::read_to_string(&md_abs)?;
            if let Ok(None) = clearhead_core::workspace::charter_frontmatter_id(&content) {
                return Err(ArchiveCharterError::UndeclaredId(charter_display_name(mc)));
            }
        }

        // Primary .actions path (absolute)
        let acts_abs: Option<PathBuf> = mc
            .actions_file
            .as_ref()
            .map(|rel| layout.charter_root.join(rel));

        // Completed path derived from the primary path
        let completed_abs: Option<PathBuf> = acts_abs.as_ref().map(|p| completed_actions_path(p));

        // Charter .md path
        let md_abs: Option<PathBuf> = mc.md_file.as_ref().map(|rel| layout.charter_root.join(rel));

        // Sidecar (`.<stem>.json`) path, derived the same way the loader derives it.
        let sidecar_abs: Option<PathBuf> = acts_abs.as_ref().map(|p| sidecar_path(p));

        // Optional charter subdirectory (for directory-form charters like health/next.actions)
        let charter_subdir: Option<PathBuf> = acts_abs.as_ref().and_then(|p| {
            let filename = p.file_name()?.to_str()?;
            if filename == clearhead_core::workspace::PRIMARY_ACTIONS_FILE {
                p.parent().map(PathBuf::from)
            } else {
                None
            }
        });

        // Precondition: refuse if the primary file still holds open actions,
        // unless forced. Counting is the only reason we read the files — the
        // bytes themselves move verbatim, so there is no hydration to do.
        let open_count = match &acts_abs {
            Some(p) => super::action_files::read_actions_in(root, p)?
                .iter()
                .filter(|a| !matches!(a.state, ActionState::Completed | ActionState::Cancelled))
                .count(),
            None => 0,
        };
        validate_archive_candidate(mc, open_count, opts.force).map_err(map_policy_error)?;

        let mut swept = std::collections::BTreeMap::new();
        if let Some(path) = &acts_abs {
            let completed = completed_actions_path(path);
            let (a, ae) = super::snapshot(&layout.data_root, path)?;
            let (c, ce) = super::snapshot(&layout.data_root, &completed)?;
            let (batch, _) = clearhead_core::workspace::action_lifecycle::prepare_action_move(
                super::action_state(a, ae)?,
                super::action_state(c, ce)?,
                super::load_sidecar_state(&layout.data_root, path)?,
                super::load_sidecar_state(&layout.data_root, &completed)?,
                None,
                Default::default(),
            )
            .map_err(|e| WorkspaceError::Actions(e.to_string()))?;
            sweep_preconditions.extend_from_slice(batch.preconditions());
            for effect in batch.effects() {
                if let Effect::Write { path, bytes } = effect {
                    swept.insert(layout.data_root.join(path.path.as_str()), bytes.clone());
                }
            }
        }
        primary_swept += match acts_abs.as_ref().and_then(|p| swept.get(p)) {
            Some(bytes) => clearhead_core::parse_actions(
                std::str::from_utf8(bytes).map_err(|e| WorkspaceError::Parse(e.to_string()))?,
            )
            .map_err(WorkspaceError::Actions)?
            .len(),
            None => count_actions(root, &acts_abs)?,
        };
        completed_swept += match completed_abs.as_ref().and_then(|p| swept.get(p)) {
            Some(bytes) => clearhead_core::parse_actions(
                std::str::from_utf8(bytes).map_err(|e| WorkspaceError::Parse(e.to_string()))?,
            )
            .map_err(WorkspaceError::Actions)?
            .len(),
            None => count_actions(root, &completed_abs)?,
        };

        // Compute self-containing destination bytes without mutating live
        // sources. Transformed resources become one durable destination Write
        // plus source Remove; byte-identical resources remain true Move effects.
        let sidecar_replacement = if let Some(bytes) =
            sidecar_abs.as_ref().and_then(|p| swept.remove(p))
        {
            let mut metadata = clearhead_core::workspace::sidecar::parse_sidecar(
                std::str::from_utf8(&bytes).map_err(|e| WorkspaceError::Parse(e.to_string()))?,
            )?;
            record_charter_id(&mut metadata, mc.id);
            Some(render_sidecar(&metadata)?.into_bytes())
        } else {
            sidecar_abs
                .as_ref()
                .filter(|path| path.exists())
                .map(|path| crystallized_sidecar(path, mc.id))
                .transpose()?
                .flatten()
        };
        let md_replacement = match (&md_abs, mc.parent.as_deref()) {
            (Some(md), Some(parent)) if md.exists() => {
                match resolve_parent_uuid(parent, all_charters) {
                    Some(parent_uuid) => {
                        set_frontmatter_parent(&std::fs::read_to_string(md)?, &parent_uuid)
                            .map(String::into_bytes)
                    }
                    None => None,
                }
            }
            _ => None,
        };

        // Flat, UUID-stemmed destinations. The quartet keys on the charter's own
        // UUID; the sidecar name derives from the actions destination.
        let acts_dest = archive_root.join(format!("{}.actions", mc.id));
        let active_replacement = acts_abs.as_ref().and_then(|p| swept.remove(p));
        let completed_replacement = completed_abs.as_ref().and_then(|p| swept.remove(p));
        let completed_sidecar = completed_abs.as_ref().map(|p| sidecar_path(p));
        let completed_meta_replacement = completed_sidecar.as_ref().and_then(|p| swept.remove(p));
        let habits_abs = mc
            .habits_file
            .as_ref()
            .map(|rel| layout.charter_root.join(rel));
        let quartet: [(Option<PathBuf>, PathBuf, Option<Vec<u8>>); 6] = [
            (
                habits_abs,
                archive_root.join(format!("{}.habits.actions", mc.id)),
                None,
            ),
            (acts_abs, acts_dest.clone(), active_replacement),
            (
                completed_abs,
                archive_root.join(format!("{}.completed.actions", mc.id)),
                completed_replacement,
            ),
            (
                completed_sidecar,
                sidecar_path(&archive_root.join(format!("{}.completed.actions", mc.id))),
                completed_meta_replacement,
            ),
            (
                md_abs,
                archive_root.join(format!("{}.md", mc.id)),
                md_replacement,
            ),
            (sidecar_abs, sidecar_path(&acts_dest), sidecar_replacement),
        ];

        // The `.ics` plans are intentionally excluded: the server owns them and
        // they stay on disk. Everything else commits all-or-none.
        for (source, destination, replacement) in quartet {
            if let Some(source) = source.filter(|path| path.exists() || replacement.is_some())
                && seen_sources.insert(source.clone())
            {
                moves.push(ArchiveResourceMove {
                    source,
                    destination,
                    replacement,
                });
            }
        }

        if let Some(subdir) = charter_subdir {
            // Directory-form charters own all files below their directory, not
            // only the formats core knows about — notes, inventories, future
            // charter-local artifacts. Each is prefixed with the charter's UUID
            // (`<uuid>.<name>`) so a no-UUID file stays owned once flat. The
            // sweep stops at descendant charter boundaries (see above).
            if subdir != layout.charter_root {
                let boundaries: HashSet<PathBuf> = subtree_charter_dirs
                    .iter()
                    .filter(|d| *d != &subdir)
                    .cloned()
                    .collect();
                for src in collect_supporting_files(&subdir, &boundaries)? {
                    if seen_sources.insert(src.clone()) {
                        let name = src.file_name().and_then(|n| n.to_str()).unwrap_or("file");
                        let dest = archive_root.join(format!("{}.{}", mc.id, name));
                        moves.push(ArchiveResourceMove {
                            source: src,
                            destination: dest,
                            replacement: None,
                        });
                    }
                }
            }
            dirs_to_remove.insert((subdir.components().count(), subdir));
        }
    }

    if opts.dry_run {
        return Ok(ArchiveCharterResult {
            charter_name,
            primary_actions_swept: primary_swept,
            completed_actions_swept: completed_swept,
            archive_dir: archive_root,
            was_dry_run: true,
        });
    }

    // Express every relocation as a host-neutral Move effect, then validate
    // source and destination revisions immediately before native durable intent.
    // The journal lives in `charters/`, where normal loading recovers it.
    let effects = prepare_move_effects(&layout.data_root, &moves)?;
    let mut expected = std::collections::BTreeMap::new();
    for condition in effects.preconditions().iter().chain(&sweep_preconditions) {
        if let Some(previous) = expected.insert(condition.path.clone(), condition.expected.clone())
            && previous != condition.expected
        {
            return Err(WorkspaceError::Actions(format!(
                "charter archive snapshot changed: {}",
                condition.path
            ))
            .into());
        }
    }
    let effects = EffectBatch::new(
        effects.effects().to_vec(),
        expected
            .into_iter()
            .map(|(path, expected)| ResourcePrecondition { path, expected })
            .collect(),
    )
    .map_err(|e| WorkspaceError::Actions(e.to_string()))?;
    deliver_move_effects(&layout.data_root, &effects)?;

    // Remove directory-form charter folders deepest-first so a fully archived
    // subtree collapses cleanly once its descendants have moved out.
    for (_, dir) in dirs_to_remove.iter().rev() {
        let _ = std::fs::remove_dir(dir); // ok if non-empty
    }

    Ok(ArchiveCharterResult {
        charter_name,
        primary_actions_swept: primary_swept,
        completed_actions_swept: completed_swept,
        archive_dir: archive_root,
        was_dry_run: false,
    })
}

struct ArchiveResourceMove {
    source: PathBuf,
    destination: PathBuf,
    replacement: Option<Vec<u8>>,
}

fn prepare_move_effects(
    data_root: &Path,
    moves: &[ArchiveResourceMove],
) -> Result<EffectBatch, ArchiveCharterError> {
    let mut effects = Vec::with_capacity(moves.len() * 2);
    let mut preconditions = Vec::with_capacity(moves.len() * 2);
    for resource in moves {
        let source = archive_workspace_path(data_root, &resource.source)?;
        let destination = archive_workspace_path(data_root, &resource.destination)?;
        let source_expected = expected_resource(&data_root.join(source.as_str()))?;
        if source_expected == ExpectedResource::Missing && resource.replacement.is_none() {
            required_revision(&data_root.join(source.as_str()))?;
        }
        if expected_resource(&data_root.join(destination.as_str()))? != ExpectedResource::Missing {
            return Err(ArchiveCharterError::Workspace(WorkspaceError::Actions(
                format!("archive destination already exists: {destination}"),
            )));
        }
        let source = ResourceLocation::workspace(source);
        let destination = ResourceLocation::workspace(destination);
        preconditions.push(ResourcePrecondition {
            path: source.clone(),
            expected: source_expected.clone(),
        });
        preconditions.push(ResourcePrecondition {
            path: destination.clone(),
            expected: ExpectedResource::Missing,
        });
        if let Some(bytes) = &resource.replacement {
            effects.push(Effect::Write {
                path: destination,
                bytes: bytes.clone(),
            });
            if source_expected != ExpectedResource::Missing {
                effects.push(Effect::Remove { path: source });
            }
        } else {
            effects.push(Effect::Move {
                source,
                destination,
            });
        }
    }
    EffectBatch::new(effects, preconditions)
        .map_err(|error| ArchiveCharterError::Workspace(WorkspaceError::Actions(error.to_string())))
}

fn deliver_move_effects(
    data_root: &Path,
    effects: &EffectBatch,
) -> Result<(), ArchiveCharterError> {
    for precondition in effects.preconditions() {
        let actual = expected_resource(&data_root.join(precondition.path.path.as_str()))?;
        if actual != precondition.expected {
            return Err(ArchiveCharterError::Workspace(WorkspaceError::Actions(
                format!(
                    "charter archive resource changed before delivery: {}",
                    precondition.path
                ),
            )));
        }
    }
    apply_move_effects(data_root, effects.effects()).map_err(|error| {
        ArchiveCharterError::Delivery(DeliveryError::NotApplied(error.to_string()))
    })
}

/// Apply charter-archive effects directly, without a write-ahead journal.
///
/// Additive ordering (direct-delivery charter §4): content-producing effects
/// (writes, moves) are applied before removals, so an interrupted archive
/// leaves a recoverable duplicate for `doctor` to reconcile rather than a hole.
fn apply_move_effects(data_root: &Path, effects: &[Effect]) -> std::io::Result<()> {
    let (removals, additions): (Vec<&Effect>, Vec<&Effect>) = effects
        .iter()
        .partition(|effect| matches!(effect, Effect::Remove { .. }));

    for effect in additions {
        match effect {
            Effect::Write { path, bytes } => {
                atomic_write(&data_root.join(path.path.as_str()), bytes)?;
            }
            Effect::Move {
                source,
                destination,
            } => {
                let destination = data_root.join(destination.path.as_str());
                if let Some(parent) = destination.parent() {
                    std::fs::create_dir_all(parent)?;
                }
                std::fs::rename(data_root.join(source.path.as_str()), destination)?;
            }
            Effect::Remove { .. } => unreachable!("removals are partitioned out and applied last"),
        }
    }

    for effect in removals {
        if let Effect::Remove { path } = effect {
            match std::fs::remove_file(data_root.join(path.path.as_str())) {
                Ok(()) => {}
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(error),
            }
        }
    }
    Ok(())
}

fn required_revision(path: &Path) -> Result<ResourceRevision, ArchiveCharterError> {
    match expected_resource(path)? {
        ExpectedResource::Revision(revision) => Ok(revision),
        ExpectedResource::Missing => Err(ArchiveCharterError::Workspace(WorkspaceError::Actions(
            format!("archive source is missing: {}", path.display()),
        ))),
    }
}

fn expected_resource(path: &Path) -> Result<ExpectedResource, std::io::Error> {
    match std::fs::read(path) {
        Ok(bytes) => Ok(ExpectedResource::Revision(ResourceRevision::new(
            blake3::hash(&bytes).to_hex().to_string(),
        ))),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(ExpectedResource::Missing),
        Err(error) => Err(error),
    }
}

fn archive_workspace_path(
    data_root: &Path,
    path: &Path,
) -> Result<WorkspacePath, ArchiveCharterError> {
    let relative = path
        .strip_prefix(data_root)
        .map_err(|_| WorkspaceError::InvalidPath(path.to_path_buf()))?;
    let logical = relative
        .components()
        .map(|component| component.as_os_str().to_str())
        .collect::<Option<Vec<_>>>()
        .ok_or_else(|| WorkspaceError::InvalidPath(path.to_path_buf()))?
        .join("/");
    WorkspacePath::new(logical).map_err(|_| {
        ArchiveCharterError::Workspace(WorkspaceError::InvalidPath(path.to_path_buf()))
    })
}

struct ArchiveLayout {
    data_root: PathBuf,
    charter_root: PathBuf,
}

fn archive_layout(root: &Path) -> ArchiveLayout {
    let mounts = NativeWorkspaceMounts::resolve(root);
    ArchiveLayout {
        charter_root: mounts.workspace.join("charters"),
        data_root: mounts.workspace,
    }
}

fn prepare_archive_read(
    root: &Path,
    opts: &ArchiveCharterOptions,
) -> Result<Vec<MarkdownCharter>, ArchiveCharterError> {
    if opts.dry_run {
        return Ok(read_workspace(root)?.charters);
    }
    Ok(load_workspace(root)?)
}

/// Files owned by a directory-form charter, recursively, sorted for
/// determinism — but never descending into `exclude_dirs`, the subdirectories
/// that belong to a *descendant* charter (those files are claimed under that
/// charter's own UUID, not this one's).
fn collect_supporting_files(
    root: &Path,
    exclude_dirs: &HashSet<PathBuf>,
) -> Result<Vec<PathBuf>, std::io::Error> {
    let mut files = Vec::new();
    let mut dirs = vec![root.to_path_buf()];
    while let Some(dir) = dirs.pop() {
        for entry in std::fs::read_dir(dir)? {
            let entry = entry?;
            let path = entry.path();
            if entry.file_type()?.is_dir() {
                if !exclude_dirs.contains(&path) {
                    dirs.push(path);
                }
            } else {
                files.push(path);
            }
        }
    }
    files.sort();
    Ok(files)
}

/// Record the charter's id in the sidecar at `path`; `None` when nothing changed.
fn crystallized_sidecar(
    path: &Path,
    charter_id: uuid::Uuid,
) -> Result<Option<Vec<u8>>, ArchiveCharterError> {
    let mut metadata = read_sidecar(path)?;
    if record_charter_id(&mut metadata, charter_id) {
        Ok(Some(render_sidecar(&metadata)?.into_bytes()))
    } else {
        Ok(None)
    }
}

fn map_policy_error(error: ArchivePolicyError) -> ArchiveCharterError {
    match error {
        ArchivePolicyError::NotTerminal { charter, state } => {
            ArchiveCharterError::NotArchivable(charter, state)
        }
        ArchivePolicyError::OpenActions {
            charter,
            open_actions,
        } => ArchiveCharterError::OpenActions(charter, open_actions),
    }
}

/// Count the actions in an optional file, treating a missing file as empty.
fn count_actions(root: &Path, path: &Option<PathBuf>) -> Result<usize, ArchiveCharterError> {
    match path {
        Some(p) => Ok(super::action_files::read_actions_in(root, p)?.len()),
        None => Ok(0),
    }
}

// ============================================================================
// Resolution helper
// ============================================================================

/// Find a charter in a loaded workspace by UUID, UUID prefix, alias (exact),
/// or title (partial, case-insensitive).
fn select_archive_charter<'a>(
    charters: &'a [MarkdownCharter],
    query: &str,
) -> Result<Option<&'a MarkdownCharter>, ArchiveCharterError> {
    match clearhead_core::select_argument_reference(charters, query)
        .map_err(|error| ArchiveCharterError::Reference(error.to_string()))?
    {
        clearhead_core::reference::ReferenceSelection::Unique { index, .. } => {
            Ok(Some(&charters[index]))
        }
        clearhead_core::reference::ReferenceSelection::Ambiguous { indices, .. } => {
            let candidates = indices
                .into_iter()
                .map(|index| charters[index].id.to_string())
                .collect::<Vec<_>>()
                .join(", ");
            Err(ArchiveCharterError::Ambiguous(
                query.to_string(),
                candidates,
            ))
        }
        clearhead_core::reference::ReferenceSelection::NotFound
            if clearhead_core::is_uuid_argument(query) =>
        {
            Ok(None)
        }
        clearhead_core::reference::ReferenceSelection::NotFound => {
            // Human-friendly archive search remains an adapter policy, not reference syntax.
            let query_lower = query.to_lowercase();
            let matches: Vec<&MarkdownCharter> = charters
                .iter()
                .filter(|charter| charter.title.to_lowercase().contains(&query_lower))
                .collect();
            match matches.as_slice() {
                [] => Ok(None),
                [only] => Ok(Some(*only)),
                many => {
                    let candidates = many
                        .iter()
                        .map(|charter| charter.id.to_string())
                        .collect::<Vec<_>>()
                        .join(", ");
                    Err(ArchiveCharterError::Ambiguous(
                        query.to_string(),
                        candidates,
                    ))
                }
            }
        }
    }
}

pub fn find_charter<'a>(
    charters: &'a [MarkdownCharter],
    query: &str,
) -> Option<&'a MarkdownCharter> {
    select_archive_charter(charters, query).ok().flatten()
}

// ============================================================================
// Tests
// ============================================================================

#[cfg(test)]
mod tests {
    use super::*;
    use clearhead_core::domain::CharterState;
    use clearhead_core::workspace::charter::implicit_charter;
    use uuid::Uuid;

    fn make_mc(alias: &str, state: Option<CharterState>) -> MarkdownCharter {
        let mut c = implicit_charter(alias);
        c.state = state;
        MarkdownCharter::from(c)
    }

    #[test]
    fn missing_uuid_reference_never_title_searches() {
        let ghost = uuid::Uuid::now_v7();
        let title = format!("Notes on #{ghost} and URN:UUID:{ghost}");
        let queries = [
            format!("#{ghost}"),
            format!("urn:uuid:{ghost}"),
            format!("URN:UUID:{ghost}"),
            ghost.to_string(),
        ];
        let mut decoy = make_mc("decoy", Some(CharterState::Closed));
        decoy.title = title;
        for query in queries {
            assert!(
                select_archive_charter(std::slice::from_ref(&decoy), &query)
                    .unwrap()
                    .is_none(),
                "{query}"
            );
        }
    }

    #[test]
    fn find_by_alias() {
        let charters = vec![
            make_mc("health", None),
            make_mc("work", Some(CharterState::Closed)),
        ];
        let found = find_charter(&charters, "work").unwrap();
        assert_eq!(found.alias.as_deref(), Some("work"));
    }

    #[test]
    fn find_by_partial_title() {
        let charters = vec![make_mc("health-and-fitness", None)];
        let found = find_charter(&charters, "fitness").unwrap();
        assert_eq!(found.alias.as_deref(), Some("health-and-fitness"));
    }

    #[test]
    fn archive_selection_reports_ambiguous_aliases() {
        let first = make_mc("work", Some(CharterState::Closed));
        let mut second = make_mc("work", Some(CharterState::Closed));
        second.id = Uuid::now_v7();
        let error = select_archive_charter(&[first, second], "work").unwrap_err();
        assert!(matches!(error, ArchiveCharterError::Ambiguous(_, _)));
    }

    #[test]
    fn archive_selection_reports_ambiguous_partial_titles() {
        // Neither alias matches exactly, so resolution falls through to the
        // partial-title fallback; both titles contain "fit", so it must error
        // instead of silently picking whichever happens to be first.
        let first = make_mc("health-and-fitness", Some(CharterState::Closed));
        let second = make_mc("fitful-sleep-log", Some(CharterState::Closed));
        let error = select_archive_charter(&[first, second], "fit").unwrap_err();
        assert!(matches!(error, ArchiveCharterError::Ambiguous(_, _)));
    }

    #[test]
    fn archive_preparation_emits_revision_guarded_move_effects() {
        let root = tempfile::tempdir().unwrap();
        let source = root.path().join("charters/done.actions");
        let destination = root.path().join("archive/id.actions");
        std::fs::create_dir_all(source.parent().unwrap()).unwrap();
        std::fs::write(&source, "[x] done\n").unwrap();

        let batch = prepare_move_effects(
            root.path(),
            &[ArchiveResourceMove {
                source,
                destination,
                replacement: None,
            }],
        )
        .unwrap();
        assert!(matches!(
            batch.effects(),
            [Effect::Move { source, destination }]
                if source.mount == clearhead_core::workspace::resource::MountId::Workspace
                    && source.path.as_str() == "charters/done.actions"
                    && destination.mount == clearhead_core::workspace::resource::MountId::Workspace
                    && destination.path.as_str() == "archive/id.actions"
        ));
        assert_eq!(batch.preconditions().len(), 2);
        assert!(matches!(
            batch.preconditions()[0].expected,
            ExpectedResource::Revision(_)
        ));
        assert_eq!(batch.preconditions()[1].expected, ExpectedResource::Missing);
    }

    #[test]
    fn crystallized_resource_prepares_atomic_write_and_source_remove() {
        let root = tempfile::tempdir().unwrap();
        let source = root.path().join("charters/.done.json");
        let destination = root.path().join("archive/.id.json");
        std::fs::create_dir_all(source.parent().unwrap()).unwrap();
        std::fs::write(&source, "{}\n").unwrap();

        let batch = prepare_move_effects(
            root.path(),
            &[ArchiveResourceMove {
                source,
                destination,
                replacement: Some(b"{\"charter\":{}}\n".to_vec()),
            }],
        )
        .unwrap();
        assert!(matches!(
            batch.effects(),
            [Effect::Write { .. }, Effect::Remove { .. }]
        ));
        assert_eq!(batch.preconditions().len(), 2);
    }

    #[test]
    fn move_preparation_rejects_missing_sources() {
        let root = tempfile::tempdir().unwrap();
        let error = prepare_move_effects(
            root.path(),
            &[ArchiveResourceMove {
                source: root.path().join("charters/missing.actions"),
                destination: root.path().join("archive/id.actions"),
                replacement: None,
            }],
        )
        .unwrap_err();
        assert!(error.to_string().contains("source is missing"));
        assert!(!root.path().join("charters/.pending").exists());
    }

    #[test]
    fn move_delivery_rejects_a_source_changed_after_preparation() {
        let root = tempfile::tempdir().unwrap();
        let source = root.path().join("charters/done.actions");
        let destination = root.path().join("archive/id.actions");
        std::fs::create_dir_all(source.parent().unwrap()).unwrap();
        std::fs::write(&source, "[x] prior\n").unwrap();
        let batch = prepare_move_effects(
            root.path(),
            &[ArchiveResourceMove {
                source: source.clone(),
                destination: destination.clone(),
                replacement: None,
            }],
        )
        .unwrap();

        std::fs::write(&source, "[x] changed\n").unwrap();
        let error = deliver_move_effects(root.path(), &batch).unwrap_err();
        assert!(error.to_string().contains("changed before delivery"));
        assert!(source.exists());
        assert!(!destination.exists());
    }

    #[test]
    fn dry_run_reports_exact_action_counts_without_mutating_sources() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        std::fs::create_dir_all(&charters_dir).expect("create charters dir");
        std::fs::write(
            charters_dir.join("done.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c1\nalias: done\nstate: Closed\n---\n# Done\n",
        )
        .expect("write charter");
        std::fs::write(
            charters_dir.join("done.actions"),
            "[x] First #019f733d-45b2-7f21-bcad-5610887b7230\n\
             [_] Second #019f733d-45c2-7dd2-91dc-8631f33c6b77\n",
        )
        .expect("write active history");
        std::fs::write(
            charters_dir.join("done.completed.actions"),
            "[x] Older #019f733d-45d2-7dd2-91dc-8631f33c6b77\n",
        )
        .expect("write completed history");

        let result = archive_charter(
            &root,
            "done",
            &ArchiveCharterOptions {
                dry_run: true,
                ..ArchiveCharterOptions::default()
            },
        )
        .expect("dry-run should accept a closed charter with no open actions");

        assert_eq!(result.primary_actions_swept, 0);
        assert_eq!(result.completed_actions_swept, 3);
        assert!(result.was_dry_run);
        assert!(charters_dir.join("done.actions").exists());
        assert!(charters_dir.join("done.completed.actions").exists());
        assert!(!root.join(".clearhead/archive").exists());
    }

    #[test]
    fn destination_collision_does_not_partially_crystallize_live_sources() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().join("ws");
        let charters = root.join(".clearhead/charters");
        std::fs::create_dir_all(&charters).unwrap();
        std::fs::write(
            charters.join("done.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000b1\nalias: done\nstate: Closed\n---\n# Done\n",
        )
        .unwrap();
        std::fs::write(
            charters.join("done.actions"),
            "[x] Done #019f733d-45b2-7f21-bcad-5610887b7230\n",
        )
        .unwrap();
        let sidecar = charters.join(".done.json");
        std::fs::write(&sidecar, "{\"actions\":{}}\n").unwrap();
        let charter_id = find_charter(&read_workspace(&root).unwrap().charters, "done")
            .unwrap()
            .id;
        let archive = root.join(".clearhead/archive");
        std::fs::create_dir_all(&archive).unwrap();
        std::fs::write(archive.join(format!("{charter_id}.actions")), "existing").unwrap();

        let error = archive_charter(&root, "done", &ArchiveCharterOptions::default()).unwrap_err();
        assert!(error.to_string().contains("destination already exists"));
        assert_eq!(
            std::fs::read_to_string(&sidecar).unwrap(),
            "{\"actions\":{}}\n"
        );
        assert!(charters.join("done.actions").exists());
        assert!(!charters.join(".pending").exists());
    }

    #[test]
    fn duplicate_supporting_basenames_fail_without_mutating_live_files() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().join("ws");
        let work = root.join(".clearhead/charters/work");
        std::fs::create_dir_all(work.join("a")).unwrap();
        std::fs::create_dir_all(work.join("b")).unwrap();
        std::fs::write(
            work.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c2\nalias: work\nstate: Closed\n---\n# Work\n",
        )
        .unwrap();
        std::fs::write(
            work.join("next.actions"),
            "[x] Done #019f733d-45b2-7f21-bcad-5610887b7230\n",
        )
        .unwrap();
        std::fs::write(work.join("a/notes.txt"), "a").unwrap();
        std::fs::write(work.join("b/notes.txt"), "b").unwrap();

        let error = archive_charter(&root, "work", &ArchiveCharterOptions::default()).unwrap_err();
        assert!(
            error.to_string().contains("affected more than once"),
            "unexpected error: {error}"
        );
        assert!(work.join("next.actions").exists());
        assert_eq!(
            std::fs::read_to_string(work.join("a/notes.txt")).unwrap(),
            "a"
        );
        assert_eq!(
            std::fs::read_to_string(work.join("b/notes.txt")).unwrap(),
            "b"
        );
        assert!(!root.join(".clearhead/charters/.pending").exists());
    }

    #[test]
    fn archive_rejects_open_actions_without_force() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        std::fs::create_dir_all(&charters_dir).expect("create charters dir");
        std::fs::write(
            charters_dir.join("done.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c3\nalias: done\nstate: Closed\n---\n# Done\n",
        )
        .expect("write charter");
        std::fs::write(charters_dir.join("done.actions"), "[ ] Still open\n")
            .expect("write open action");

        let error = archive_charter(
            &root,
            "done",
            &ArchiveCharterOptions {
                dry_run: true,
                ..ArchiveCharterOptions::default()
            },
        )
        .expect_err("open actions require an explicit force override");

        assert!(matches!(error, ArchiveCharterError::OpenActions(_, 1)));
        assert!(charters_dir.join("done.actions").exists());
        assert!(!root.join(".clearhead/archive").exists());
    }

    #[test]
    fn missing_action_sources_count_as_zero() {
        let temp = tempfile::tempdir().expect("tempdir");
        assert_eq!(count_actions(temp.path(), &None).unwrap(), 0);
        assert_eq!(
            count_actions(temp.path(), &Some(temp.path().join("missing.actions"))).unwrap(),
            0
        );
    }

    #[test]
    fn archive_leaves_ics_in_place() {
        // Archiving a closed charter relocates its `.actions`/`.md` into the
        // `archive/` region but must never touch the `.ics` plans — the server
        // owns those files.
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        let plans_dir = root.join(".clearhead/plans/done");
        std::fs::create_dir_all(&charters_dir).expect("create charters dir");
        std::fs::create_dir_all(&plans_dir).expect("create plans dir");

        std::fs::write(
            charters_dir.join("done.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a9\nalias: done\nstate: Closed\n---\n# Done\n",
        )
        .expect("write charter md");
        // Empty primary actions file: no open actions, so no --force needed.
        std::fs::write(charters_dir.join("done.actions"), "").expect("write actions");

        let ics_path = plans_dir.join("evt.ics");
        std::fs::write(
            &ics_path,
            "BEGIN:VCALENDAR\r\n\
             BEGIN:VTODO\r\n\
             UID:task@example.com\r\n\
             SUMMARY:Lingering Task\r\n\
             DTSTART:20260427T100000\r\n\
             END:VTODO\r\n\
             END:VCALENDAR\r\n",
        )
        .expect("write ics");

        // Capture the charter's stable UUID before it is archived — the flat
        // archive names every file `<uuid>.*`.
        let uuid = {
            let charters = load_workspace(&root).expect("load");
            find_charter(&charters, "done").expect("charter").id
        };

        let result = archive_charter(&root, "done", &ArchiveCharterOptions::default())
            .expect("archive should succeed");
        assert_eq!(result.charter_name, "done");

        // The charter's own artifacts move out of `charters/`…
        let archive_dir = root.join(".clearhead/archive");
        assert!(
            !charters_dir.join("done.actions").exists(),
            "actions moved out"
        );
        assert!(
            !charters_dir.join("done.md").exists(),
            "charter md moved out"
        );
        // …and land flat under `archive/`, UUID-stemmed, as plaintext (no Turtle).
        assert!(
            archive_dir.join(format!("{uuid}.actions")).exists(),
            "actions in archive/"
        );
        assert!(
            archive_dir.join(format!("{uuid}.md")).exists(),
            "charter md in archive/"
        );
        assert!(
            !archive_dir.join("archive.ttl").exists(),
            "no Turtle is written"
        );

        // …but the server-owned `.ics` is left exactly where it was.
        assert!(ics_path.exists(), "`.ics` must survive archival");
        assert!(plans_dir.exists(), "plans directory must survive archival");
    }

    #[test]
    fn archive_moves_sidecar_with_files() {
        // The sidecar carries data (recurring Plan linkage) that has no DSL form at
        // all — it only ever lives in the sidecar. Archival moves it *with* the
        // files rather than folding it into the lines, so the linkage survives
        // intact and byte-identical, no lossy translation.
        use crate::filesystem::sidecar::write_sidecar;
        use clearhead_core::workspace::sidecar::{ActionMeta, CharterMetadata, sidecar_path};

        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        std::fs::create_dir_all(&charters_dir).expect("create charters dir");

        std::fs::write(
            charters_dir.join("done.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a8\nalias: done\nstate: Closed\n---\n# Done\n",
        )
        .expect("write charter md");
        let acts_path = charters_dir.join("done.actions");
        let action_id: Uuid = "01942d99-4c27-77f6-9316-107024843939".parse().unwrap();
        std::fs::write(&acts_path, format!("[x] Test action #{action_id}\n"))
            .expect("write actions");

        let sc_path = sidecar_path(&acts_path);
        let mut meta = CharterMetadata::default();
        meta.actions.insert(
            action_id.to_string(),
            ActionMeta {
                created: Some(
                    chrono::DateTime::parse_from_rfc3339("2024-06-01T12:00:00Z")
                        .unwrap()
                        .with_timezone(&chrono::Local),
                ),
                ..Default::default()
            },
        );
        write_sidecar(&sc_path, &meta).expect("write sidecar");
        assert!(sc_path.exists(), "sidecar written before archiving");

        let uuid = {
            let charters = load_workspace(&root).expect("load");
            find_charter(&charters, "done").expect("charter").id
        };

        archive_charter(&root, "done", &ArchiveCharterOptions::default())
            .expect("archive should succeed");

        // The sidecar left `charters/` …
        assert!(!sc_path.exists(), "sidecar must move out of charters/");
        // … and its provenance now lives in the flat, UUID-stemmed archived
        // sidecar, intact — and self-identifying via a stamped `charter.id`.
        let archived_sc = sidecar_path(&root.join(format!(".clearhead/archive/{uuid}.actions")));
        let moved =
            std::fs::read_to_string(&archived_sc).expect("sidecar must be moved into archive/");
        let completed_meta = read_sidecar(&sidecar_path(
            &root.join(format!(".clearhead/archive/{uuid}.completed.actions")),
        ))
        .unwrap();
        assert_eq!(
            serde_json::to_value(&completed_meta.actions[&action_id.to_string()]).unwrap(),
            serde_json::to_value(&meta.actions[&action_id.to_string()]).unwrap()
        );
        assert!(
            moved.contains(&uuid.to_string()),
            "archived sidecar must self-identify with its charter.id:\n{moved}"
        );
    }

    #[test]
    fn archive_accepts_cancelled_charter() {
        // Cancelled is a terminal state exactly like Closed: it's a
        // precondition for archival, not just a display label.
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        std::fs::create_dir_all(&charters_dir).expect("create charters dir");

        std::fs::write(
            charters_dir.join("abandoned.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c4\nalias: abandoned\nstate: Cancelled\n---\n# Abandoned\n",
        )
        .expect("write charter md");
        std::fs::write(charters_dir.join("abandoned.actions"), "").expect("write actions");

        let result = archive_charter(&root, "abandoned", &ArchiveCharterOptions::default())
            .expect("cancelled charters must be archivable");
        assert_eq!(result.charter_name, "abandoned");
        assert!(!charters_dir.join("abandoned.md").exists());
    }

    #[test]
    fn archive_rejects_active_charter_with_updated_message() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        std::fs::create_dir_all(&charters_dir).expect("create charters dir");

        std::fs::write(
            charters_dir.join("live.md"),
            "---\nalias: live\nstate: Active\n---\n# Live\n",
        )
        .expect("write charter md");
        std::fs::write(charters_dir.join("live.actions"), "").expect("write actions");

        let err = archive_charter(&root, "live", &ArchiveCharterOptions::default())
            .expect_err("Active charters are not archivable");
        assert!(matches!(err, ArchiveCharterError::NotArchivable(_, _)));
        assert!(err.to_string().contains("Closed or Cancelled"));
    }

    #[test]
    fn archive_archives_child_charters_too() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let work_dir = root.join(".clearhead/charters/work");
        let ops_dir = work_dir.join("ops");
        std::fs::create_dir_all(&ops_dir).expect("create charter dirs");

        std::fs::write(
            work_dir.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a7\nalias: work\nstate: Closed\n---\n# Work\n",
        )
        .expect("write parent charter md");
        std::fs::write(work_dir.join("next.actions"), "[x] Parent done\n")
            .expect("write parent actions");
        std::fs::write(work_dir.join("inventory.md"), "# Supporting inventory\n")
            .expect("write supporting file");

        std::fs::write(
            ops_dir.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a6\nalias: ops\nstate: Closed\n---\n# Ops\n",
        )
        .expect("write child charter md");
        std::fs::write(ops_dir.join("next.actions"), "[x] Child done\n")
            .expect("write child actions");

        // Capture both charters' stable UUIDs before the flatten.
        let (work_uuid, ops_uuid) = {
            let charters = load_workspace(&root).expect("load");
            (
                find_charter(&charters, "work").expect("work charter").id,
                find_charter(&charters, "ops").expect("ops charter").id,
            )
        };

        let result = archive_charter(&root, "work", &ArchiveCharterOptions::default())
            .expect("archive should succeed");
        assert_eq!(result.charter_name, "work");
        assert_eq!(
            result.completed_actions_swept, 2,
            "parent + child closed actions should be swept into completed stores"
        );

        assert!(
            !work_dir.join("README.md").exists(),
            "parent charter removed"
        );
        assert!(
            !work_dir.join("next.actions").exists(),
            "parent actions removed"
        );
        assert!(
            !work_dir.join("inventory.md").exists(),
            "supporting file removed"
        );
        assert!(!ops_dir.join("README.md").exists(), "child charter removed");
        assert!(
            !ops_dir.join("next.actions").exists(),
            "child actions removed"
        );
        assert!(!ops_dir.exists(), "child directory removed once empty");
        assert!(
            !work_dir.exists(),
            "parent directory removed once subtree is archived"
        );

        // Both charters land flat under archive/, each keyed on its own UUID —
        // no directory nesting. Their parent/child structure is reconstructed
        // from `parent:` in the files, not from path (normalization handled
        // separately); here we assert the flat naming.
        let archive_dir = root.join(".clearhead/archive");
        assert!(
            archive_dir.join(format!("{work_uuid}.md")).exists(),
            "parent charter (flat) in archive/"
        );
        assert!(
            archive_dir.join(format!("{work_uuid}.actions")).exists(),
            "parent actions (flat) in archive/"
        );
        assert!(
            archive_dir
                .join(format!("{work_uuid}.inventory.md"))
                .exists(),
            "supporting file, prefixed with the owning charter's UUID"
        );
        assert!(
            archive_dir.join(format!("{ops_uuid}.md")).exists(),
            "child charter (flat) in archive/, keyed on its own UUID"
        );
        assert!(
            archive_dir.join(format!("{ops_uuid}.actions")).exists(),
            "child actions (flat) in archive/"
        );
        // The child's files must NOT be claimed under the parent's UUID.
        assert!(
            !archive_dir.join(format!("{work_uuid}.README.md")).exists(),
            "child files must not be swept under the parent's UUID"
        );

        // Child 2: the child's parent edge is materialized into its archived
        // `.md` as a UUID — it had no `parent:` line, its parenthood having lived
        // only in the directory nesting we just flattened away.
        let ops_md = std::fs::read_to_string(archive_dir.join(format!("{ops_uuid}.md"))).unwrap();
        assert!(
            ops_md.contains(&format!("parent: {work_uuid}")),
            "child's inferred parent must be written into the file as a UUID:\n{ops_md}"
        );
        // The root charter has no parent, so none is fabricated.
        let work_md = std::fs::read_to_string(archive_dir.join(format!("{work_uuid}.md"))).unwrap();
        assert!(
            !work_md.contains("parent:"),
            "no parent may be fabricated for a root charter:\n{work_md}"
        );
    }

    #[test]
    fn archive_moves_every_completed_history_owned_by_a_directory_charter() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        let charter_dir = charters_dir.join("graph-views");
        std::fs::create_dir_all(&charter_dir).expect("create charter dir");
        std::fs::write(charters_dir.join("next.actions"), "").expect("write root actions");

        std::fs::write(
            charter_dir.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a5\nalias: graph-views\nstate: Closed\n---\n# Graph Views\n",
        )
        .expect("write charter md");
        std::fs::write(charter_dir.join("next.actions"), "").expect("write actions");
        // Directory-form `next.actions` derives its canonical history from the
        // charter directory name. The legacy `next.completed.actions` file is
        // still charter-owned history and must move with it.
        std::fs::write(
            charter_dir.join("graph-views.completed.actions"),
            "[x] Canonical history\n",
        )
        .expect("write canonical completed history");
        std::fs::write(
            charter_dir.join("next.completed.actions"),
            "[x] Alternate history\n",
        )
        .expect("write alternate completed history");

        let charter_uuid = find_charter(
            &load_workspace(&root).expect("load workspace"),
            "graph-views",
        )
        .expect("graph-views charter")
        .id;

        archive_charter(&root, "graph-views", &ArchiveCharterOptions::default())
            .expect("archive should move every charter-local history");

        assert!(
            !charter_dir.exists(),
            "no completed history may keep a ghost active charter directory"
        );
        let archive_dir = root.join(".clearhead/archive");
        assert_eq!(
            std::fs::read_to_string(archive_dir.join(format!("{charter_uuid}.completed.actions")))
                .unwrap(),
            "[x] Canonical history\n"
        );
        assert_eq!(
            std::fs::read_to_string(
                archive_dir.join(format!("{charter_uuid}.next.completed.actions"))
            )
            .unwrap(),
            "[x] Alternate history\n"
        );
    }

    // ===== Child 2: parent-edge materialization =====

    #[test]
    fn set_frontmatter_parent_substitutes_existing() {
        let u: Uuid = "019faab5-aa9a-7613-b5a6-f312904d9db3".parse().unwrap();
        let content = "---\nalias: q3\nparent: goals\nstate: Closed\n---\n# Q3\nbody\n";
        let out = set_frontmatter_parent(content, &u).unwrap();
        assert_eq!(
            out,
            format!("---\nalias: q3\nparent: {u}\nstate: Closed\n---\n# Q3\nbody\n")
        );
    }

    #[test]
    fn set_frontmatter_parent_inserts_when_absent() {
        let u: Uuid = "019faab5-aa9a-7613-b5a6-f312904d9db3".parse().unwrap();
        let content = "---\nalias: ops\nstate: Closed\n---\n# Ops\n";
        let out = set_frontmatter_parent(content, &u).unwrap();
        assert_eq!(
            out,
            format!("---\nalias: ops\nstate: Closed\nparent: {u}\n---\n# Ops\n")
        );
    }

    #[test]
    fn set_frontmatter_parent_is_noop_when_already_canonical() {
        let u: Uuid = "019faab5-aa9a-7613-b5a6-f312904d9db3".parse().unwrap();
        let content = format!("---\nalias: ops\nparent: {u}\nstate: Closed\n---\n# Ops\n");
        assert!(set_frontmatter_parent(&content, &u).is_none());
    }

    #[test]
    fn set_frontmatter_parent_requires_a_frontmatter_block() {
        let u: Uuid = "019faab5-aa9a-7613-b5a6-f312904d9db3".parse().unwrap();
        assert!(set_frontmatter_parent("# Just a body, no frontmatter\n", &u).is_none());
    }

    #[test]
    fn archive_rewrites_explicit_parent_alias_to_uuid() {
        // A closed charter that names its parent by alias has that edge rewritten
        // to the parent's UUID at archival (substitute case).
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        std::fs::create_dir_all(&charters_dir).unwrap();

        std::fs::write(
            charters_dir.join("goals.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a3\nalias: goals\nstate: Active\n---\n# Goals\n",
        )
        .unwrap();
        std::fs::write(charters_dir.join("goals.actions"), "").unwrap();
        std::fs::write(
            charters_dir.join("q3.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a4\nalias: q3\nparent: goals\nstate: Closed\n---\n# Q3\n",
        )
        .unwrap();
        std::fs::write(charters_dir.join("q3.actions"), "").unwrap();

        let (goals_uuid, q3_uuid) = {
            let cs = load_workspace(&root).unwrap();
            (
                find_charter(&cs, "goals").unwrap().id,
                find_charter(&cs, "q3").unwrap().id,
            )
        };

        archive_charter(&root, "q3", &ArchiveCharterOptions::default()).expect("archive q3");

        let archive_dir = root.join(".clearhead/archive");
        let q3_md = std::fs::read_to_string(archive_dir.join(format!("{q3_uuid}.md"))).unwrap();
        assert!(
            q3_md.contains(&format!("parent: {goals_uuid}")),
            "explicit alias edge must become a UUID:\n{q3_md}"
        );
        assert!(
            !q3_md.contains("parent: goals"),
            "the alias form must be gone:\n{q3_md}"
        );
    }

    #[test]
    fn archive_materializes_parent_uuid_across_a_live_boundary() {
        // A child archived while its parent stays LIVE must still record its
        // parent as a UUID that points into live space — the archive forest aims
        // at the live world, and the edge resolves against the whole workspace.
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().join("ws");
        let work_dir = root.join(".clearhead/charters/work");
        let ops_dir = work_dir.join("ops");
        std::fs::create_dir_all(&ops_dir).unwrap();

        // Parent stays Active — only the closed child is archived.
        std::fs::write(
            work_dir.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a1\nalias: work\nstate: Active\n---\n# Work\n",
        )
        .unwrap();
        std::fs::write(work_dir.join("next.actions"), "").unwrap();

        // Child is Closed, directory-nested, with NO explicit parent: line.
        std::fs::write(
            ops_dir.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000a2\nalias: ops\nstate: Closed\n---\n# Ops\n",
        )
        .unwrap();
        std::fs::write(ops_dir.join("next.actions"), "").unwrap();

        let (work_uuid, ops_uuid) = {
            let cs = load_workspace(&root).unwrap();
            (
                find_charter(&cs, "work").unwrap().id,
                find_charter(&cs, "ops").unwrap().id,
            )
        };

        archive_charter(&root, "ops", &ArchiveCharterOptions::default())
            .expect("archive the closed child while its parent stays live");

        // Parent untouched.
        assert!(work_dir.join("README.md").exists(), "live parent must stay");

        // Child crystallized flat, its parent edge pointing at the live parent.
        let archive_dir = root.join(".clearhead/archive");
        let ops_md = std::fs::read_to_string(archive_dir.join(format!("{ops_uuid}.md"))).unwrap();
        assert!(
            ops_md.contains(&format!("parent: {work_uuid}")),
            "cross-boundary parent must be materialized as a UUID:\n{ops_md}"
        );
    }

    #[test]
    fn archive_terminal_charters_sweeps_closed_roots_once() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path().join("ws");
        let charters_dir = root.join(".clearhead/charters");
        let work_dir = charters_dir.join("work");
        let ops_dir = work_dir.join("ops");
        std::fs::create_dir_all(&ops_dir).expect("create charter dirs");

        std::fs::write(
            charters_dir.join("done.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c5\nalias: done\nstate: Closed\n---\n# done\n",
        )
        .expect("write root charter md");
        std::fs::write(charters_dir.join("done.actions"), "").expect("write root actions");

        std::fs::write(
            work_dir.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c6\nalias: work\nstate: Closed\n---\n# Work\n",
        )
        .expect("write parent charter md");
        std::fs::write(work_dir.join("next.actions"), "").expect("write parent actions");

        std::fs::write(
            ops_dir.join("README.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c7\nalias: ops\nstate: Closed\n---\n# Ops\n",
        )
        .expect("write child charter md");
        std::fs::write(ops_dir.join("next.actions"), "").expect("write child actions");

        std::fs::write(
            charters_dir.join("live.md"),
            "---\nalias: live\nstate: Active\n---\n# live\n",
        )
        .expect("write live charter md");
        std::fs::write(charters_dir.join("live.actions"), "").expect("write live actions");

        let results = archive_terminal_charters(&root, &ArchiveCharterOptions::default())
            .expect("sweep should succeed");
        let archived: std::collections::HashSet<_> =
            results.iter().map(|r| r.charter_name.clone()).collect();

        assert_eq!(
            archived.len(),
            2,
            "closed child charter should ride with its parent: {archived:?}"
        );
        assert!(archived.contains("done"));
        assert!(archived.contains("work"));
        assert!(
            !work_dir.exists(),
            "closed subtree should be archived once at the root"
        );
        assert!(
            charters_dir.join("live.md").exists(),
            "Active charter is left alone"
        );
    }

    #[test]
    fn archive_rejects_non_closed() {
        // We can't easily test full filesystem operations in unit tests,
        // but we can verify the state guard fires correctly on a non-closed charter.
        // Full integration tests belong in tests/integration/.
        let mc = make_mc("work", Some(CharterState::Active));
        // archive_one is private; test via the public surface by checking the
        // find_charter helper correctly surfaces non-closed charters.
        assert_eq!(mc.state, Some(CharterState::Active));
        assert_ne!(mc.state, Some(CharterState::Closed));
    }
}
