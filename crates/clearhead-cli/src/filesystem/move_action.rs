//! Move root actions to another charter (`clearhead move action`), of the same
//! workspace or another one in view, all or nothing.
//!
//! Each action keeps its id and brings its subtree, its sidecar entries and its
//! notes. A tree lives wholly in the open or the completed file of its charter
//! and lands in the same kind of file of the destination. A path predecessor
//! names the charter it sits in, so one that resolved to a moved action is
//! rewritten to its `#<uuid>`; every other reference resolves as before. The
//! calendar event of a dated action moves to the destination's collection, so
//! the next sync finds one event where it looks. One checked effect batch
//! delivers everything, or nothing.
//!
//! Between workspaces there are two batches: the destination's goes first and is
//! undone if the source's fails, so an interruption leaves an action twice,
//! never lost. Each workspace's `doctor` sees only its own, so a move that
//! would leave a predecessor pointing across is refused. So is one of an action
//! linked to a calendar event or a Habit, whose other half would stay behind.

use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::path::{Path, PathBuf};

use clearhead_core::domain::{Charter, DomainModel, PredecessorRef, collect_subtree_ids};
use clearhead_core::workspace::action_files::completed_actions_path;
use clearhead_core::workspace::actions::{OutputFormat, format};
use clearhead_core::workspace::calendar::ics::calendar_component_uids;
use clearhead_core::workspace::mutate_actions::{ActionResourceState, SidecarResourceState};
use clearhead_core::workspace::resource::{
    Effect, EffectBatch, ExpectedResource, ResourceLocation, ResourcePrecondition, WorkspacePath,
};
use clearhead_core::workspace::sidecar::render_sidecar;
use clearhead_core::workspace::{MarkdownCharter, WorkspaceError};
use clearhead_core::{ReferenceOptions, ReferenceTarget, resolve_reference};
use uuid::Uuid;

use super::calendar::observe_calendar_resources;
use super::durability::atomic_write;
use super::mounts::load_workspace_model;
use super::{
    NativeWorkspaceMounts, action_state, deliver, load_sidecar_state, snapshot,
    validate_preconditions,
};

/// What a move does, for the caller to show.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ActionMovePlan {
    /// The roots that move, with their names.
    pub roots: Vec<(Uuid, String)>,
    /// How many actions move in all, children included.
    pub total: usize,
    /// Files whose text changes.
    pub writes: Vec<String>,
    /// Calendar events that change collection, old path to new path.
    pub events: Vec<(String, String)>,
}

struct Edit {
    /// The data root its paths are relative to.
    root: PathBuf,
    state: ActionResourceState,
    meta: SidecarResourceState,
    dirty: bool,
    meta_dirty: bool,
}

impl Edit {
    fn load(root: &Path, path: &Path) -> Result<Self, WorkspaceError> {
        let (snap, expected) = snapshot(root, path)?;
        Ok(Self {
            root: root.to_path_buf(),
            state: action_state(snap, expected)?,
            meta: load_sidecar_state(root, path)?,
            dirty: false,
            meta_dirty: false,
        })
    }
}

fn refuse(message: impl Into<String>) -> WorkspaceError {
    WorkspaceError::Actions(message.into())
}

/// Move `ids` (with their trees) from `workspace_root` into the charter
/// `destination` of `destination_root`, often the same. A child is refused
/// unless `as_root`. With `dry_run`, only plan.
pub fn move_actions(
    workspace_root: &Path,
    destination_root: &Path,
    ids: &[Uuid],
    destination: Uuid,
    as_root: bool,
    dry_run: bool,
) -> Result<ActionMovePlan, WorkspaceError> {
    // One workspace can be reached by two paths; it is still one.
    let workspace_root = &std::fs::canonicalize(workspace_root)?;
    let destination_root = &std::fs::canonicalize(destination_root)?;
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    let data_root = mounts.workspace.clone();
    let charter_root = data_root.join("charters");
    let workspace = load_workspace_model(workspace_root)?;
    let target_mounts = NativeWorkspaceMounts::resolve(destination_root);
    let across = target_mounts.workspace != data_root;
    let target_workspace = if across {
        Some(load_workspace_model(destination_root)?)
    } else {
        None
    };
    let target = target_workspace
        .as_ref()
        .unwrap_or(&workspace)
        .charters
        .iter()
        .find(|charter| charter.id == destination)
        .ok_or_else(|| refuse(format!("charter {destination} not found in its workspace")))?;
    let target_name = target.alias.clone().unwrap_or_else(|| target.title.clone());
    let target_file = target.actions_file.as_ref().ok_or_else(|| {
        refuse(format!(
            "charter '{target_name}' has no actions file to move into"
        ))
    })?;
    let target_active = target_mounts.charter_root().join(target_file);
    let target_completed = completed_actions_path(&target_active);

    // Every charter's open and completed file, with its sidecar, and the
    // destination's.
    let mut edits: BTreeMap<PathBuf, Edit> = BTreeMap::new();
    let mut owners: Vec<(PathBuf, PathBuf)> = Vec::new(); // (open, completed)
    for charter in &workspace.charters {
        let Some(file) = &charter.actions_file else {
            continue;
        };
        let open = charter_root.join(file);
        let done = completed_actions_path(&open);
        for path in [&open, &done] {
            if !edits.contains_key(path) {
                edits.insert(path.clone(), Edit::load(&data_root, path)?);
            }
        }
        owners.push((open, done));
    }
    if across {
        for path in [&target_active, &target_completed] {
            edits.insert(path.clone(), Edit::load(&target_mounts.workspace, path)?);
        }
    }

    // Path references resolve against the workspace as it is now.
    let model = DomainModel {
        charters: workspace
            .charters
            .iter()
            .cloned()
            .map(|charter| {
                let mut charter = Charter::from(charter);
                if let Some(file) = workspace
                    .charters
                    .iter()
                    .find(|c| c.id == charter.id)
                    .and_then(|c| c.actions_file.as_ref())
                {
                    let done = completed_actions_path(&charter_root.join(file));
                    charter
                        .actions
                        .extend(edits[&done].state.actions.iter().cloned());
                }
                charter
            })
            .collect(),
        objectives: Vec::new(),
    };

    // Which trees move, and from where.
    let mut trees: Vec<(PathBuf, Uuid)> = Vec::new(); // (source file, root)
    let mut moving: HashSet<Uuid> = HashSet::new();
    let mut detached: HashSet<Uuid> = HashSet::new();
    for &id in ids {
        let (source, _) = owners
            .iter()
            .flat_map(|(open, done)| [open, done])
            .map(|path| (path, &edits[path].state.actions))
            .find(|(_, actions)| actions.iter().any(|a| a.id == id))
            .ok_or_else(|| refuse(format!("action {id} not found in this workspace")))?;
        if *source == target_active || *source == target_completed {
            return Err(refuse(format!(
                "action {id} is already in charter '{target_name}'"
            )));
        }
        let action = edits[source]
            .state
            .actions
            .iter()
            .find(|a| a.id == id)
            .expect("found above");
        if action.parent_id.is_some() {
            if !as_root {
                return Err(refuse(format!(
                    "action {id} ('{}') is a child; pass --as-root to move it as a root",
                    action.name
                )));
            }
            detached.insert(id);
        }
        trees.push((source.clone(), id));
    }
    // A tree named twice, or inside another named tree, moves once.
    let all: Vec<(PathBuf, Uuid)> = trees.clone();
    trees.retain(|(source, id)| {
        !all.iter().any(|(other_source, other)| {
            other != id
                && other_source == source
                && collect_subtree_ids(&edits[source].state.actions, *other).contains(id)
        })
    });
    trees.dedup_by_key(|(_, id)| *id);
    let mut roots = Vec::new();
    for (source, id) in &trees {
        roots.push((
            *id,
            edits[source]
                .state
                .actions
                .iter()
                .find(|a| a.id == *id)
                .map(|a| a.name.clone())
                .unwrap_or_default(),
        ));
        moving.extend(collect_subtree_ids(&edits[source].state.actions, *id));
    }

    // An alias is a path segment under its charter: keep it unambiguous there.
    for (source, id) in &trees {
        let moved = edits[source].state.actions.iter().find(|a| a.id == *id);
        if let Some(alias) = moved.and_then(|a| a.alias.as_deref()) {
            let clash = [&target_active, &target_completed].into_iter().any(|path| {
                edits[path]
                    .state
                    .actions
                    .iter()
                    .any(|a| a.parent_id.is_none() && a.alias.as_deref() == Some(alias))
            });
            if clash {
                return Err(refuse(format!(
                    "charter '{target_name}' already has a root action with the alias '{alias}'"
                )));
            }
        }
    }

    if across {
        refuse_split(&workspace.charters, &edits, &data_root, &model, &moving)?;
    }

    // A path to a moved action must keep resolving.
    let names_moved = |raw: &str| {
        raw.contains('/')
            && matches!(
                resolve_reference(&model, raw, &ReferenceOptions::default()),
                Ok(ReferenceTarget::Action(id)) if moving.contains(&id)
            )
    };
    for charter in &workspace.charters {
        let base = charter.base.iter().flat_map(|base| &base.predecessors);
        if let Some(pred) = base.into_iter().find(|p| names_moved(&p.raw_ref)) {
            return Err(refuse(format!(
                "charter base of '{}' names a moved action by path ('{}'); change it to '#<uuid>' first",
                charter.alias.as_deref().unwrap_or(&charter.title),
                pred.raw_ref
            )));
        }
    }
    for edit in edits.values_mut() {
        for action in &mut edit.state.actions {
            for pred in action.predecessors.iter_mut().flatten() {
                if names_moved(&pred.raw_ref) {
                    let id = pred.resolved_uuid.or_else(|| {
                        match resolve_reference(&model, &pred.raw_ref, &ReferenceOptions::default())
                        {
                            Ok(ReferenceTarget::Action(id)) => Some(id),
                            _ => None,
                        }
                    });
                    if let Some(id) = id {
                        pred.raw_ref = format!("#{id}");
                        edit.dirty = true;
                    }
                }
            }
        }
    }

    // Move the trees and their sidecar state.
    let mut moved_plan_uids: Vec<(Uuid, String)> = Vec::new();
    for (source, root) in &trees {
        let destination_path = if owners.iter().any(|(_, done)| done == source) {
            target_completed.clone()
        } else {
            target_active.clone()
        };
        let ids: BTreeSet<Uuid> = collect_subtree_ids(&edits[source].state.actions, *root)
            .into_iter()
            .collect();
        let mut tree: Vec<_> = edits[source]
            .state
            .actions
            .iter()
            .filter(|a| ids.contains(&a.id))
            .cloned()
            .collect();
        for action in &mut tree {
            if detached.contains(&action.id) {
                action.parent_id = None;
            }
        }
        let from = edits.get_mut(source).expect("loaded");
        from.state.actions.retain(|a| !ids.contains(&a.id));
        from.dirty = true;
        from.meta_dirty = true;
        let mut entries = Vec::new();
        for id in &ids {
            let key = id.to_string();
            if let Some(plan) = from
                .meta
                .metadata
                .actions
                .get(&key)
                .and_then(|m| m.plan.as_ref())
            {
                moved_plan_uids.push((*id, plan.uid.clone()));
            }
            entries.push((
                key.clone(),
                from.meta.metadata.actions.remove(&key),
                from.meta.metadata.notes.remove(&key),
            ));
        }
        let to = edits.get_mut(&destination_path).expect("loaded");
        to.state.actions.extend(tree);
        to.dirty = true;
        to.meta_dirty = true;
        for (key, meta, notes) in entries {
            if let Some(meta) = meta {
                to.meta.metadata.actions.insert(key.clone(), meta);
            }
            if let Some(notes) = notes {
                to.meta.metadata.notes.insert(key, notes);
            }
        }
    }

    // Calendar events follow into the destination's collection.
    let mut event_moves: Vec<(ResourceLocation, ResourceLocation, ExpectedResource)> = Vec::new();
    if !across && let Some(collection) = target.plans_dir.as_ref().and_then(|dir| dir.to_str()) {
        let observation = observe_calendar_resources(workspace_root)?;
        let uids: HashSet<&str> = moved_plan_uids
            .iter()
            .map(|(_, uid)| uid.as_str())
            .collect();
        for resource in &observation.resources {
            if resource.charter_name == collection {
                continue;
            }
            let source = std::str::from_utf8(&resource.bytes)
                .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
            if !calendar_component_uids(source)?
                .iter()
                .any(|uid| uids.contains(uid.as_str()))
            {
                continue;
            }
            let path = resource.location.path.as_str();
            let old = format!("{}/", resource.charter_name);
            let Some(at) = path.rfind(&old) else { continue };
            let moved = format!("{}{collection}/{}", &path[..at], &path[at + old.len()..]);
            let destination = ResourceLocation::new(
                resource.location.mount,
                WorkspacePath::new(&moved).map_err(|e| refuse(e.to_string()))?,
            );
            event_moves.push((
                resource.location.clone(),
                destination,
                ExpectedResource::Revision(resource.revision.clone()),
            ));
        }
    }

    let plan = ActionMovePlan {
        roots,
        total: moving.len(),
        writes: edits
            .values()
            .filter(|edit| edit.dirty)
            .map(|edit| {
                let path = edit.state.path.as_str();
                if edit.root == data_root {
                    path.to_owned()
                } else {
                    edit.root.join(path).display().to_string()
                }
            })
            .collect(),
        events: event_moves
            .iter()
            .map(|(from, to, _)| (from.path.as_str().to_owned(), to.path.as_str().to_owned()))
            .collect(),
    };
    if dry_run {
        return Ok(plan);
    }

    let (mut effects, mut preconditions) = writes(&edits, &data_root)?;
    for (from, to, expected) in event_moves {
        preconditions.push(ResourcePrecondition {
            path: from.clone(),
            expected,
        });
        preconditions.push(ResourcePrecondition {
            path: to.clone(),
            expected: ExpectedResource::Missing,
        });
        effects.push(Effect::Move {
            source: from,
            destination: to,
        });
    }
    let batch = EffectBatch::new(effects, preconditions).map_err(|e| refuse(e.to_string()))?;
    if !across {
        deliver(&mounts, &batch)?;
        return Ok(plan);
    }

    let (effects, preconditions) = writes(&edits, &target_mounts.workspace)?;
    let arrival = EffectBatch::new(effects, preconditions).map_err(|e| refuse(e.to_string()))?;
    validate_preconditions(&mounts, batch.preconditions())?;
    let mut before = Vec::new();
    for condition in arrival.preconditions() {
        let path = target_mounts.physical_path(&condition.path)?;
        let bytes = match condition.expected {
            ExpectedResource::Missing => None,
            ExpectedResource::Revision(_) => Some(std::fs::read(&path)?),
        };
        before.push((path, bytes));
    }
    let Err(error) = deliver(&target_mounts, &arrival).and_then(|()| deliver(&mounts, &batch))
    else {
        return Ok(plan);
    };
    for (path, bytes) in before {
        let undone = match bytes {
            Some(bytes) => atomic_write(&path, bytes),
            None if path.exists() => std::fs::remove_file(&path),
            None => Ok(()),
        };
        undone.map_err(|undo| {
            refuse(format!(
                "{error}; and {} could not be put back ({undo}), so the moved actions may be in both workspaces",
                path.display()
            ))
        })?;
    }
    Err(error)
}

/// The writes, and what they rely on, for the changed files under one data root.
fn writes(
    edits: &BTreeMap<PathBuf, Edit>,
    root: &Path,
) -> Result<(Vec<Effect>, Vec<ResourcePrecondition>), WorkspaceError> {
    let mut effects = Vec::new();
    let mut preconditions = Vec::new();
    let mut write = |path: &WorkspacePath, expected: &ExpectedResource, bytes: Vec<u8>| {
        let path = ResourceLocation::workspace(path.clone());
        preconditions.push(ResourcePrecondition {
            path: path.clone(),
            expected: expected.clone(),
        });
        effects.push(Effect::Write { path, bytes });
    };
    for edit in edits
        .values()
        .filter(|edit| edit.dirty && edit.root == root)
    {
        let text = format(&edit.state.actions, OutputFormat::Actions, None, None)
            .map_err(|e| refuse(e.to_string()))?;
        write(&edit.state.path, &edit.state.expected, text.into_bytes());
        if edit.meta_dirty {
            let sidecar = render_sidecar(&edit.meta.metadata)?;
            write(&edit.meta.path, &edit.meta.expected, sidecar.into_bytes());
        }
    }
    Ok((effects, preconditions))
}

/// Refuse to take `moving` out of the workspace when something it is tied to
/// would stay: a predecessor either way, a calendar event, a Habit.
fn refuse_split(
    charters: &[MarkdownCharter],
    edits: &BTreeMap<PathBuf, Edit>,
    root: &Path,
    model: &DomainModel,
    moving: &HashSet<Uuid>,
) -> Result<(), WorkspaceError> {
    let target = |pred: &PredecessorRef| {
        pred.resolved_uuid.or_else(|| {
            match resolve_reference(model, &pred.raw_ref, &ReferenceOptions::default()) {
                Ok(ReferenceTarget::Action(id) | ReferenceTarget::Charter(id)) => Some(id),
                _ => None,
            }
        })
    };
    let here: BTreeMap<Uuid, &str> = edits
        .values()
        .filter(|edit| edit.root == root)
        .flat_map(|edit| &edit.state.actions)
        .map(|action| (action.id, action.name.as_str()))
        .chain(
            charters
                .iter()
                .map(|charter| (charter.id, charter.title.as_str())),
        )
        .collect();
    let split = |waiter: &str, moves: bool, pred: &PredecessorRef| {
        let on = target(pred)?;
        let name = here.get(&on)?;
        (moving.contains(&on) != moves).then(|| {
            refuse(format!(
                "'{waiter}' waits on '{name}', and a link can't cross workspaces: move both, or remove the link first"
            ))
        })
    };
    for edit in edits.values().filter(|edit| edit.root == root) {
        for action in &edit.state.actions {
            let moves = moving.contains(&action.id);
            for pred in action.predecessors.iter().flatten() {
                if let Some(refusal) = split(&action.name, moves, pred) {
                    return Err(refusal);
                }
            }
            let meta = edit.meta.metadata.actions.get(&action.id.to_string());
            let tie = meta.and_then(|meta| {
                let event = meta.plan.as_ref().map(|_| "a calendar event");
                event.or(meta.occurrence.as_ref().map(|_| "a Habit"))
            });
            if let Some(tie) = tie.filter(|_| moves) {
                return Err(refuse(format!(
                    "'{}' has {tie}, which can't follow it to another workspace",
                    action.name
                )));
            }
        }
    }
    for charter in charters {
        for pred in charter.base.iter().flat_map(|base| &base.predecessors) {
            if let Some(refusal) = split(&charter.title, false, pred) {
                return Err(refusal);
            }
        }
    }
    Ok(())
}
