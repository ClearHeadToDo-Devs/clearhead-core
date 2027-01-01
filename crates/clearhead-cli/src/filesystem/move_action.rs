//! Move root actions to another charter of the same workspace
//! (`clearhead move action`), all or nothing.
//!
//! Each action keeps its id and brings its subtree, its sidecar entries and its
//! notes. A tree lives wholly in the open or the completed file of its charter
//! and lands in the same kind of file of the destination. A path predecessor
//! names the charter it sits in, so one that resolved to a moved action is
//! rewritten to its `#<uuid>`; every other reference resolves as before. The
//! calendar event of a dated action moves to the destination's collection, so
//! the next sync finds one event where it looks. One checked effect batch
//! delivers everything, or nothing.

use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::path::{Path, PathBuf};

use clearhead_core::domain::{Charter, DomainModel, collect_subtree_ids};
use clearhead_core::workspace::WorkspaceError;
use clearhead_core::workspace::action_files::completed_actions_path;
use clearhead_core::workspace::actions::{OutputFormat, format};
use clearhead_core::workspace::calendar::ics::calendar_component_uids;
use clearhead_core::workspace::mutate_actions::{ActionResourceState, SidecarResourceState};
use clearhead_core::workspace::resource::{
    Effect, EffectBatch, ExpectedResource, ResourceLocation, ResourcePrecondition, WorkspacePath,
};
use clearhead_core::workspace::sidecar::render_sidecar;
use clearhead_core::{ReferenceOptions, ReferenceTarget, resolve_reference};
use uuid::Uuid;

use super::calendar::observe_calendar_resources;
use super::mounts::load_workspace_model;
use super::{NativeWorkspaceMounts, action_state, deliver, load_sidecar_state, snapshot};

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
    state: ActionResourceState,
    meta: SidecarResourceState,
    dirty: bool,
    meta_dirty: bool,
}

fn refuse(message: impl Into<String>) -> WorkspaceError {
    WorkspaceError::Actions(message.into())
}

/// Move `ids` (with their trees) into the charter `destination`. A child is
/// refused unless `as_root`. With `dry_run`, only plan.
pub fn move_actions(
    workspace_root: &Path,
    ids: &[Uuid],
    destination: Uuid,
    as_root: bool,
    dry_run: bool,
) -> Result<ActionMovePlan, WorkspaceError> {
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    let data_root = mounts.workspace.clone();
    let charter_root = data_root.join("charters");
    let workspace = load_workspace_model(workspace_root)?;
    let target = workspace
        .charters
        .iter()
        .find(|charter| charter.id == destination)
        .ok_or_else(|| refuse(format!("charter {destination} not found in this workspace")))?;
    let target_name = target.alias.clone().unwrap_or_else(|| target.title.clone());
    let target_file = target.actions_file.as_ref().ok_or_else(|| {
        refuse(format!(
            "charter '{target_name}' has no actions file to move into"
        ))
    })?;
    let target_active = charter_root.join(target_file);
    let target_completed = completed_actions_path(&target_active);

    // Every charter's open and completed file, with its sidecar.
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
                let (snap, expected) = snapshot(&data_root, path)?;
                edits.insert(
                    path.clone(),
                    Edit {
                        state: action_state(snap, expected)?,
                        meta: load_sidecar_state(&data_root, path)?,
                        dirty: false,
                        meta_dirty: false,
                    },
                );
            }
        }
        owners.push((open, done));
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
    if let Some(collection) = target.plans_dir.as_ref().and_then(|dir| dir.to_str()) {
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
            .map(|edit| edit.state.path.as_str().to_owned())
            .collect(),
        events: event_moves
            .iter()
            .map(|(from, to, _)| (from.path.as_str().to_owned(), to.path.as_str().to_owned()))
            .collect(),
    };
    if dry_run {
        return Ok(plan);
    }

    let mut effects = Vec::new();
    let mut preconditions = Vec::new();
    for edit in edits.values().filter(|edit| edit.dirty) {
        effects.push(Effect::Write {
            path: ResourceLocation::workspace(edit.state.path.clone()),
            bytes: format(&edit.state.actions, OutputFormat::Actions, None, None)
                .map_err(|e| refuse(e.to_string()))?
                .into_bytes(),
        });
        preconditions.push(ResourcePrecondition {
            path: ResourceLocation::workspace(edit.state.path.clone()),
            expected: edit.state.expected.clone(),
        });
        if edit.meta_dirty {
            effects.push(Effect::Write {
                path: ResourceLocation::workspace(edit.meta.path.clone()),
                bytes: render_sidecar(&edit.meta.metadata)?.into_bytes(),
            });
            preconditions.push(ResourcePrecondition {
                path: ResourceLocation::workspace(edit.meta.path.clone()),
                expected: edit.meta.expected.clone(),
            });
        }
    }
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
    deliver(&mounts, &batch)?;
    Ok(plan)
}
