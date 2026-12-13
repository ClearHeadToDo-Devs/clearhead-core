//! Native plans-vdir discovery, immutable reads, and sync-store persistence.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};

use chrono::Local;
use uuid::Uuid;

use clearhead_core::PlanComponentKind;
use clearhead_core::domain::{ActionState, DomainModel};
use clearhead_core::workspace::OccurrenceOp;
use clearhead_core::workspace::calendar::habit_projection::plan_habit_exports;
use clearhead_core::workspace::calendar::ics::{
    ICSPlan, PlanActionProjection, calendar_component_uids, parse_ics, plan_id_from_ics_uid,
    render_occurrence_deviation, render_plan_resource_with_component,
};
use clearhead_core::workspace::calendar::plans::{
    infer_plan_charter_name_for_workspace, infer_plan_parent_for_workspace,
};
use clearhead_core::workspace::calendar::reconcile::{
    AppliedSync, CalendarSyncPreparationInput, MaterializedOccurrenceArchiveState,
    MaterializedOccurrencePreparationInput, PlanResourceState, SyncActionResourceState,
    SyncCodecMigration, SyncConflictChoice, SyncImport, SyncLifecycleEntry, SyncLifecycleKind,
    SyncMirrorResourceState, SyncPlanLink, SyncPlanTemplate, SyncPlanUnlink, SyncReport,
    occurrence_links, plan_one_off_sync, plan_recurring_occurrence_sync,
    prepare_master_rollforward_changes, prepare_master_rollforwards,
    prepare_materialized_occurrence_resolution, prepare_sync, sync_import_actions_file,
};
use clearhead_core::workspace::calendar::sync_store::{PlansSyncStore, decode_plans_sync_store};
use clearhead_core::workspace::resource::{
    Effect, EffectBatch, ExpectedResource, MountInventory, ReadPlan, ResourceLocation,
    ResourcePrecondition, ResourceRevision, WorkspaceMounts, WorkspacePath,
};
use clearhead_core::workspace::{
    WorkspaceError, completed_actions_path, parse_actions, parse_sidecar, sidecar_path,
};
use clearhead_core::{Plan, action_mirror_path};

use crate::filesystem::mounts::NativeWorkspaceMounts;

/// One immutable native `.ics` resource in the effective plans mount.
#[derive(Clone, Debug)]
pub struct CalendarResource {
    pub location: ResourceLocation,
    pub path: PathBuf,
    /// Path relative to the effective plans root, including collection and file.
    pub relative_path: PathBuf,
    pub charter_name: String,
    pub inferred_parent: Option<String>,
    pub bytes: Vec<u8>,
    pub revision: ResourceRevision,
}

/// Immutable effective-vdir evidence retained for stale inventory validation.
#[derive(Clone, Debug)]
pub struct CalendarObservation {
    pub mounts: NativeWorkspaceMounts,
    pub inventory: MountInventory,
    pub resources: Vec<CalendarResource>,
}

/// Report and delivery tally computed from the same locked sync evidence.
#[derive(Debug)]
pub struct CalendarSyncResult {
    pub report: SyncReport,
    pub applied: AppliedSync,
    pub rolled_forward: usize,
}

/// Read-only result from the exact planner used by an applied calendar sync.
#[derive(Debug)]
pub struct CalendarSyncPreview {
    pub report: SyncReport,
    pub rolled_forward: usize,
}

/// Policy for an explicitly requested calendar synchronization.
#[derive(Clone, Copy, Debug, Default)]
pub struct CalendarSyncOptions {
    /// Accept an emptied calendar as deletion evidence instead of refusing sync.
    pub force_delete: bool,
}

struct PreparedCalendarSync {
    mounts: NativeWorkspaceMounts,
    inventory: clearhead_core::workspace::resource::WorkspaceMounts<MountInventory>,
    report: SyncReport,
    prepared: (EffectBatch, AppliedSync),
    rolled_forward: usize,
}

/// Discover and read all visible `.ics` resources from the workspace's plans vdir.
pub fn read_calendar_resources(
    workspace_root: &Path,
) -> Result<Vec<CalendarResource>, WorkspaceError> {
    Ok(observe_calendar_resources(workspace_root)?.resources)
}

/// Observe the plans inventory and immutable resource bytes together.
pub fn observe_calendar_resources(
    workspace_root: &Path,
) -> Result<CalendarObservation, WorkspaceError> {
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    let inventory = mounts.inventory()?;
    let paths = inventory
        .workspace
        .files
        .paths()
        .filter(|path| calendar_relative_path(path).is_some())
        .cloned();
    let read_plans = WorkspaceMounts {
        workspace: ReadPlan::new(paths),
        external_plans: None,
    };
    let reads = mounts.read(&read_plans, &inventory)?;
    let evidence = &reads.workspace;
    if let Some(failure) = evidence.failures.first() {
        return Err(WorkspaceError::Actions(format!(
            "could not read calendar resource {}: {}",
            failure.path, failure.message
        )));
    }

    let root_charter = mounts.root_charter();
    let mut resources = Vec::new();
    for snapshot in evidence.snapshot.resources() {
        let Some(relative_path) = calendar_relative_path(snapshot.path()) else {
            continue;
        };
        let relative = PathBuf::from(relative_path);
        let Some(charter_name) = infer_plan_charter_name_for_workspace(&relative, root_charter)
        else {
            continue;
        };
        let inferred_parent = infer_plan_parent_for_workspace(&relative, root_charter);
        let location = ResourceLocation::workspace(snapshot.path().clone());
        resources.push(CalendarResource {
            path: mounts.physical_path(&location)?,
            location,
            relative_path: relative,
            charter_name,
            inferred_parent,
            bytes: snapshot.bytes().to_vec(),
            revision: snapshot.revision().clone(),
        });
    }
    resources.sort_by(|left, right| left.relative_path.cmp(&right.relative_path));
    Ok(CalendarObservation {
        mounts,
        inventory: inventory.workspace,
        resources,
    })
}

/// Recompute and deliver one calendar sync from fresh evidence under the native lock.
pub fn sync_calendar(
    workspace_root: &Path,
    conflict: Option<&SyncConflictChoice>,
) -> Result<CalendarSyncResult, WorkspaceError> {
    sync_calendar_with_component(workspace_root, conflict, PlanComponentKind::VTodo)
}

pub fn sync_calendar_with_component(
    workspace_root: &Path,
    conflict: Option<&SyncConflictChoice>,
    configured_component: PlanComponentKind,
) -> Result<CalendarSyncResult, WorkspaceError> {
    sync_calendar_with_options(
        workspace_root,
        conflict,
        configured_component,
        CalendarSyncOptions::default(),
    )
}

pub fn sync_calendar_with_options(
    workspace_root: &Path,
    conflict: Option<&SyncConflictChoice>,
    configured_component: PlanComponentKind,
    options: CalendarSyncOptions,
) -> Result<CalendarSyncResult, WorkspaceError> {
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);

    let planned = prepare_calendar_sync(
        workspace_root,
        conflict,
        configured_component,
        options,
        mounts,
    )?;
    if planned.mounts.inventory()? != planned.inventory {
        return Err(WorkspaceError::Actions(
            "workspace or plans vdir changed before calendar sync delivery".into(),
        ));
    }
    let (batch, applied) = planned.prepared;
    super::deliver(&planned.mounts, &batch)?;
    Ok(CalendarSyncResult {
        report: planned.report,
        applied,
        rolled_forward: planned.rolled_forward,
    })
}

/// Compute the exact Plan-native lifecycle sync without locking, journaling, or delivery.
pub fn preview_calendar_sync_with_component(
    workspace_root: &Path,
    conflict: Option<&SyncConflictChoice>,
    configured_component: PlanComponentKind,
) -> Result<CalendarSyncPreview, WorkspaceError> {
    preview_calendar_sync_with_options(
        workspace_root,
        conflict,
        configured_component,
        CalendarSyncOptions::default(),
    )
}

pub fn preview_calendar_sync_with_options(
    workspace_root: &Path,
    conflict: Option<&SyncConflictChoice>,
    configured_component: PlanComponentKind,
    options: CalendarSyncOptions,
) -> Result<CalendarSyncPreview, WorkspaceError> {
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    let planned = prepare_calendar_sync(
        workspace_root,
        conflict,
        configured_component,
        options,
        mounts,
    )?;
    Ok(CalendarSyncPreview {
        report: planned.report,
        rolled_forward: planned.rolled_forward,
    })
}

fn prepare_calendar_sync(
    workspace_root: &Path,
    conflict: Option<&SyncConflictChoice>,
    configured_component: PlanComponentKind,
    options: CalendarSyncOptions,
    mounts: NativeWorkspaceMounts,
) -> Result<PreparedCalendarSync, WorkspaceError> {
    let inventory = mounts.inventory()?;
    let mut observed_resources = sync_read_preconditions(&mounts, &inventory)?;
    let mut workspace = crate::filesystem::mounts::load_workspace_model(workspace_root)?;
    let mut observation = observe_calendar_resources(workspace_root)?;
    if observation.inventory != inventory.workspace {
        return Err(WorkspaceError::Actions(
            "plans vdir changed while calendar sync was being read".into(),
        ));
    }

    let plans_root = mounts.plans_root();
    let store_path = WorkspacePath::new("sync/plans.json")
        .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    let store_location = ResourceLocation::workspace(store_path);
    let store_expected = expected_resource(&mounts, &store_location)?;
    let store = read_plans_sync_store(workspace_root, &plans_root)?;
    // The store has no collection paths. History evidence is store UIDs plus
    // persisted occurrence links of synced Actions (legacy recurrence may only
    // store schedule bases). Only a matching observed event proves synced data
    // survived, never current charter ownership. Legacy master history and
    // occurrence links identify events by the Plan ID derived from their UID.
    let mut historied_uids = store
        .actions
        .iter()
        .flat_map(|(id, fields)| {
            std::iter::once(id.to_string()).chain(
                fields
                    .get(clearhead_core::workspace::calendar::sync_store::UID_FIELD)
                    .and_then(|value| value.as_str())
                    .map(str::to_owned),
            )
        })
        .collect::<HashSet<_>>();
    historied_uids.extend(
        occurrence_links(
            workspace
                .charters
                .iter()
                .flat_map(|charter| charter.actions.iter().map(|action| &action.action)),
        )
        .into_iter()
        .filter(|(id, _)| store.actions.contains_key(id))
        .map(|(_, (plan_id, _))| plan_id.to_string()),
    );
    let mut populated_history = false;
    for resource in &observation.resources {
        let source = std::str::from_utf8(&resource.bytes)
            .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
        if calendar_component_uids(source)?.iter().any(|uid| {
            historied_uids.contains(uid)
                || historied_uids.contains(&plan_id_from_ics_uid(uid).to_string())
        }) {
            populated_history = true;
            break;
        }
    }
    if !options.force_delete && !store.actions.is_empty() && !populated_history {
        return Err(WorkspaceError::Actions(
            "sync calendar refused: plans vdir is missing or every collection with sync history is empty; restore the calendar or use --force-delete to accept these deletions".into(),
        ));
    }
    let now = Local::now();
    let action_resources =
        sync_action_resources(&workspace, &SyncReport::default(), &mounts, Vec::new())?;
    let metadata = habit_sync_metadata(&workspace, &action_resources);
    let habit_exports = plan_habit_exports(
        &workspace,
        &plan_resource_states(&observation.resources)?,
        &metadata,
        now.to_utc(),
    )?;
    // Native Habit resources are not inputs to the legacy one-token planner,
    // one-off import, roll-forward, or configured codec migration.
    observation
        .resources
        .retain(|resource| !habit_exports.existing.contains(&resource.location));
    for charter in &mut workspace.charters {
        charter.plans.retain(|plan| {
            let path = Path::new("plans").join(&plan.path);
            !logical_path(&path).is_ok_and(|p| {
                habit_exports
                    .existing
                    .contains(&ResourceLocation::workspace(p))
            })
        });
    }
    let plan_resources = plan_resource_states(&observation.resources)?;
    let rollforwards = prepare_master_rollforward_changes(store, &plan_resources)?;
    for write in &rollforwards.calendar_writes {
        let resource = observation
            .resources
            .iter_mut()
            .find(|resource| resource.location == write.location)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "roll-forward write has no observed calendar resource: {}",
                    write.location
                ))
            })?;
        resource.bytes = write.content.as_bytes().to_vec();
    }
    let rolled_forward = rollforwards.recorded;
    let calendar_writes = rollforwards.calendar_writes;
    let (habit_export_ids, habit_writes): (Vec<_>, Vec<_>) =
        habit_exports.creations.into_iter().unzip();
    observed_resources.extend(habit_writes.iter().map(|write| ResourcePrecondition {
        path: write.location.clone(),
        expected: ExpectedResource::Missing,
    }));
    let store = rollforwards.store;
    let model = DomainModel {
        objectives: Vec::new(),
        charters: workspace.charters.iter().cloned().map(Into::into).collect(),
    };
    let LinkedOneOffResources {
        plans: one_off_plans,
        mirrors: mut linked_mirrors,
        plan_ids: observed_one_off_plan_ids,
        unlinked: unlinked_one_off_plans,
    } = sync_linked_one_off_resources(&observation.resources, &model)?;
    let mut linked_model = model.clone();
    let mut plan_links = Vec::new();
    let mut lifecycle_imports = Vec::new();
    let uid_evidence: HashMap<Uuid, String> =
        store.field_bases(clearhead_core::workspace::calendar::sync_store::UID_FIELD)?;
    for observed in unlinked_one_off_plans {
        let uid = observed.plan.plan.external_id.clone().ok_or_else(|| {
            WorkspaceError::Parse(format!(
                "one-off Plan {} has no interoperable UID",
                observed.plan.plan.id
            ))
        })?;
        let migration_candidates = workspace
            .charters
            .iter()
            .filter(|charter| charter.plans_dir == observed.plans_dir)
            .flat_map(|charter| &charter.actions)
            .filter(|action| {
                action.action.plan_id.is_none()
                    && action.action.external_occurrence_key.is_none()
                    && (Uuid::parse_str(&uid).ok() == Some(action.action.id)
                        || uid_evidence.get(&action.action.id) == Some(&uid))
            })
            .map(|action| action.action.id)
            .collect::<Vec<_>>();
        let migration_action = match migration_candidates.as_slice() {
            [] => None,
            [action_id] => Some(*action_id),
            _ => {
                return Err(WorkspaceError::Parse(format!(
                    "legacy VTODO UID {uid} matches more than one unlinked Action in its charter"
                )));
            }
        };

        let action_id = if let Some(action_id) = migration_action {
            for charter in &mut linked_model.charters {
                if let Some(action) = charter
                    .actions
                    .iter_mut()
                    .find(|action| action.id == action_id)
                {
                    action.plan_id = Some(observed.plan.plan.id);
                }
            }
            action_id
        } else {
            let action_id = Uuid::now_v7();
            lifecycle_imports.push(SyncImport {
                action: action_projection_from_plan(action_id, &observed.plan)?,
                plans_dir: observed.plans_dir,
                charter_name: observed.charter_name,
            });
            action_id
        };
        linked_mirrors.push(SyncMirrorResourceState {
            action_id,
            location: observed.location,
            expected: observed.expected,
            source: Some(observed.source),
            component_kind: observed.plan.component_kind,
        });
        plan_links.push(SyncPlanLink { action_id, uid });
    }

    let linked_locations = linked_mirrors
        .iter()
        .map(|resource| (resource.action_id, resource.location.clone()))
        .collect::<HashMap<_, _>>();
    let newly_linked_ids = plan_links
        .iter()
        .map(|link| link.action_id)
        .collect::<HashSet<_>>();
    let mut plan_unlinks = Vec::new();
    let mut lifecycle = Vec::new();
    for action in linked_model.all_actions() {
        let Some(plan_id) = action.plan_id else {
            continue;
        };
        if action.external_occurrence_key.is_some() {
            continue;
        }
        let calendar_location = linked_locations.get(&action.id).cloned();
        let calendar_deleted = !observed_one_off_plan_ids.contains(&plan_id);
        let action_unscheduled = !newly_linked_ids.contains(&action.id) && action.planned.is_none();
        if calendar_deleted || action_unscheduled {
            let kind = if action_unscheduled {
                SyncLifecycleKind::ActionUnscheduled
            } else {
                SyncLifecycleKind::CalendarDeleted
            };
            lifecycle.push(SyncLifecycleEntry {
                action_id: action.id,
                kind,
            });
            plan_unlinks.push(SyncPlanUnlink {
                action_id: action.id,
                calendar_location: if action_unscheduled {
                    calendar_location
                } else {
                    None
                },
            });
        }
    }
    let unlink_ids = plan_unlinks
        .iter()
        .map(|unlink| unlink.action_id)
        .collect::<HashSet<_>>();

    let mut report = plan_one_off_sync(&linked_model, &store, &one_off_plans)?;
    let recurring_report = plan_recurring_occurrence_sync(&linked_model, &store, &one_off_plans)?;
    report.entries.extend(recurring_report.entries);
    report.warnings.extend(recurring_report.warnings);
    report.imports.extend(lifecycle_imports);
    report.lifecycle = lifecycle;
    report.habit_exports = habit_export_ids;
    report.habit_series = habit_exports.series.plan(&store)?;
    report.habit_pending = habit_exports.series.pending_ids();
    report.warnings.extend(habit_exports.warnings);
    let mut mirror_resources = linked_mirrors;
    mirror_resources.extend(sync_recurring_mirror_resources(
        &observation.resources,
        &linked_model,
    )?);
    report
        .entries
        .retain(|entry| !unlink_ids.contains(&entry.action_id));

    let existing_mirror_ids = mirror_resources
        .iter()
        .map(|resource| resource.action_id)
        .collect::<HashSet<_>>();
    let creation_ids = report
        .entries
        .iter()
        .filter_map(|entry| {
            linked_model
                .all_actions()
                .into_iter()
                .find(|action| action.id == entry.action_id)
                .filter(|action| {
                    action.plan_id.is_none()
                        && action.planned.is_some()
                        && !existing_mirror_ids.contains(&action.id)
                })
                .map(|action| action.id)
        })
        .collect::<HashSet<_>>();
    if configured_component == PlanComponentKind::VEvent {
        for entry in &mut report.entries {
            if creation_ids.contains(&entry.action_id) {
                entry.state = clearhead_core::workspace::calendar::Reconcile::NoOp;
                entry.priority = clearhead_core::workspace::calendar::Reconcile::NoOp;
                entry.contexts = clearhead_core::workspace::calendar::Reconcile::NoOp;
            }
        }
    }
    let mut report = report.resolve_conflicts(conflict)?;
    let codec_migrations = if report.tally().conflict == 0 {
        let migrations = prepare_codec_migrations(&observation.resources, configured_component)?;
        if !migrations.is_empty() {
            report.warnings.push(format!(
                "migrate {} Plan resource(s) to configured {} codec",
                migrations.len(),
                configured_component
            ));
        }
        migrations
    } else {
        report.warnings.push(
            "codec migration deferred until calendar synchronization conflicts are resolved".into(),
        );
        Vec::new()
    };

    for entry in &report.entries {
        if mirror_resources
            .iter()
            .any(|resource| resource.action_id == entry.action_id)
        {
            continue;
        }
        let (charter_idx, action_idx) = workspace
            .charters
            .iter()
            .enumerate()
            .find_map(|(charter_idx, charter)| {
                charter
                    .actions
                    .iter()
                    .position(|action| action.action.id == entry.action_id)
                    .map(|action_idx| (charter_idx, action_idx))
            })
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "sync action not found in workspace: {}",
                    entry.action_id
                ))
            })?;
        let target = action_mirror_path(
            &plans_root,
            &workspace.charters[charter_idx],
            &workspace.charters[charter_idx].actions[action_idx].action,
        );
        let (target_mounts, location, _) = mutation_target(workspace_root, &target)?;
        if target_mounts != mounts {
            return Err(WorkspaceError::Actions(format!(
                "calendar mirror target escaped the workspace plans vdir: {}",
                target.display()
            )));
        }
        let component_kind = if creation_ids.contains(&entry.action_id) {
            plan_links.push(SyncPlanLink {
                action_id: entry.action_id,
                uid: entry.action_id.to_string(),
            });
            configured_component
        } else {
            PlanComponentKind::VTodo
        };
        mirror_resources.push(SyncMirrorResourceState {
            action_id: entry.action_id,
            location,
            expected: ExpectedResource::Missing,
            source: None,
            component_kind,
        });
    }

    let action_resources = sync_action_resources(&workspace, &report, &mounts, action_resources)?;
    let templates = sync_plan_templates(&workspace, &mounts.workspace)?;
    let mut habit_series = habit_exports.series;
    habit_series.texts = habit_series
        .pull_paths(&report.habit_series)
        .into_iter()
        .map(|path| {
            let location =
                ResourceLocation::workspace(logical_path(&Path::new("charters").join(path))?);
            let source = std::fs::read_to_string(mounts.physical_path(&location)?)?;
            Ok::<_, WorkspaceError>((path.to_path_buf(), (location, source)))
        })
        .collect::<Result<_, _>>()?;
    let prepared = prepare_sync(
        CalendarSyncPreparationInput {
            workspace,
            store,
            action_resources,
            plan_links,
            plan_unlinks,
            mirror_resources,
            calendar_writes,
            habit_writes,
            habit_series,
            codec_migrations,
            templates,
            observed_resources,
            now,
            store_location,
            store_expected,
        },
        &report,
    )?;

    Ok(PreparedCalendarSync {
        mounts,
        inventory,
        report,
        prepared,
        rolled_forward,
    })
}

/// Resolve one closed materialized recurring token through native mounted delivery.
pub fn resolve_materialized_occurrence(
    workspace_root: &Path,
    occurrence_id: Uuid,
    operation: &OccurrenceOp,
    now: chrono::DateTime<Local>,
) -> Result<bool, WorkspaceError> {
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    let (mut input, inventory) = occurrence_transaction_input(workspace_root, now)?;
    input.occurrence_id = occurrence_id;
    input.operation = operation.clone();
    input.archive = materialized_occurrence_archive(&input.workspace, &mounts, occurrence_id)?;
    let (batch, changed) = prepare_materialized_occurrence_resolution(input)?;
    if changed {
        validate_occurrence_inventory(&mounts, &inventory)?;
        super::deliver(&mounts, &batch)?;
    }
    Ok(changed)
}

pub(super) fn validate_occurrence_inventory(
    mounts: &NativeWorkspaceMounts,
    inventory: &clearhead_core::workspace::resource::WorkspaceMounts<MountInventory>,
) -> Result<(), WorkspaceError> {
    if mounts.inventory()? != *inventory {
        return Err(WorkspaceError::Actions(
            "plans vdir changed while materialized occurrence was being prepared".into(),
        ));
    }
    Ok(())
}

pub(super) fn occurrence_transaction_input(
    workspace_root: &Path,
    now: chrono::DateTime<Local>,
) -> Result<
    (
        MaterializedOccurrencePreparationInput,
        clearhead_core::workspace::resource::WorkspaceMounts<MountInventory>,
    ),
    WorkspaceError,
> {
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    let inventory = mounts.inventory()?;
    let workspace = crate::filesystem::mounts::load_workspace_model(workspace_root)?;
    let observation = observe_calendar_resources(workspace_root)?;
    if observation.inventory != inventory.workspace {
        return Err(WorkspaceError::Actions(
            "plans vdir changed while materialized occurrence was being read".into(),
        ));
    }

    let plans_root = mounts.plans_root();
    let store_path = WorkspacePath::new("sync/plans.json")
        .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    let store_location = ResourceLocation::workspace(store_path);
    let store_expected = expected_resource(&mounts, &store_location)?;
    let store = read_plans_sync_store(workspace_root, &plans_root)?;
    let plan_resources = plan_resource_states(&observation.resources)?;
    let action_resources =
        sync_action_resources(&workspace, &SyncReport::default(), &mounts, Vec::new())?;
    let templates = sync_plan_templates(&workspace, &mounts.workspace)?;
    let observed_resources = sync_read_preconditions(&mounts, &inventory)?;
    Ok((
        MaterializedOccurrencePreparationInput {
            workspace,
            store,
            occurrence_id: Uuid::nil(),
            operation: OccurrenceOp::Skip,
            now,
            plan_resources,
            action_resources,
            templates,
            archive: None,
            observed_resources,
            store_location,
            store_expected,
        },
        inventory,
    ))
}

fn materialized_occurrence_archive(
    workspace: &clearhead_core::workspace::Workspace,
    mounts: &NativeWorkspaceMounts,
    occurrence_id: Uuid,
) -> Result<Option<MaterializedOccurrenceArchiveState>, WorkspaceError> {
    for charter in &workspace.charters {
        let Some(actions_file) = &charter.actions_file else {
            continue;
        };
        let completed = completed_actions_path(actions_file);
        let completed_location =
            ResourceLocation::workspace(logical_path(&Path::new("charters").join(&completed))?);
        let completed_path = mounts.physical_path(&completed_location)?;
        let content = match std::fs::read_to_string(completed_path) {
            Ok(content) => content,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
            Err(error) => return Err(error.into()),
        };
        let Some(action) = parse_actions(&content)
            .map_err(WorkspaceError::Actions)?
            .into_iter()
            .find(|action| action.id == occurrence_id)
        else {
            continue;
        };
        let sidecar = sidecar_path(&completed);
        let sidecar_location =
            ResourceLocation::workspace(logical_path(&Path::new("charters").join(sidecar))?);
        let sidecar_path = mounts.physical_path(&sidecar_location)?;
        let (metadata, sidecar_expected) = match std::fs::read(&sidecar_path) {
            Ok(bytes) => (
                parse_sidecar(
                    std::str::from_utf8(&bytes)
                        .map_err(|error| WorkspaceError::Parse(error.to_string()))?,
                )?,
                ExpectedResource::Revision(super::revision(&bytes)),
            ),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                (Default::default(), ExpectedResource::Missing)
            }
            Err(error) => return Err(error.into()),
        };
        return Ok(Some(MaterializedOccurrenceArchiveState {
            action,
            metadata,
            sidecar_location,
            sidecar_expected,
        }));
    }
    Ok(None)
}

fn habit_sync_metadata(
    workspace: &clearhead_core::workspace::Workspace,
    resources: &[SyncActionResourceState],
) -> BTreeMap<PathBuf, serde_json::Value> {
    let mut metadata = BTreeMap::new();
    for charter in workspace
        .charters
        .iter()
        .filter(|charter| !charter.habits.is_empty())
    {
        let Some(anchor) = &charter.actions_file else {
            continue;
        };
        if let Some(facts) = resources
            .iter()
            .find(|resource| &resource.actions_file == anchor)
            .and_then(|resource| resource.sidecar.extra.get("habits"))
        {
            metadata.insert(charter.plans_dir.clone(), facts.clone());
        }
    }
    metadata
}

fn plan_resource_states(
    resources: &[CalendarResource],
) -> Result<Vec<PlanResourceState>, WorkspaceError> {
    resources
        .iter()
        .map(|resource| {
            Ok(PlanResourceState {
                location: resource.location.clone(),
                source: std::str::from_utf8(&resource.bytes)
                    .map_err(|error| WorkspaceError::Parse(error.to_string()))?
                    .to_owned(),
                expected: ExpectedResource::Revision(resource.revision.clone()),
            })
        })
        .collect()
}

struct ObservedOneOffPlan {
    plan: ICSPlan,
    plans_dir: PathBuf,
    charter_name: String,
    location: ResourceLocation,
    expected: ExpectedResource,
    source: String,
}

struct LinkedOneOffResources {
    plans: Vec<ICSPlan>,
    mirrors: Vec<SyncMirrorResourceState>,
    plan_ids: HashSet<Uuid>,
    unlinked: Vec<ObservedOneOffPlan>,
}

fn prepare_codec_migrations(
    resources: &[CalendarResource],
    configured_component: PlanComponentKind,
) -> Result<Vec<SyncCodecMigration>, WorkspaceError> {
    let mut migrations = Vec::new();
    for resource in resources {
        let source = std::str::from_utf8(&resource.bytes)
            .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
        for plan in parse_ics(source, &resource.relative_path)? {
            if plan.component_kind != configured_component {
                migrations.push(SyncCodecMigration {
                    location: resource.location.clone(),
                    source: source.to_owned(),
                    plan: plan.plan,
                    component_kind: configured_component,
                });
            }
        }
    }
    Ok(migrations)
}

fn sync_recurring_mirror_resources(
    resources: &[CalendarResource],
    model: &DomainModel,
) -> Result<Vec<SyncMirrorResourceState>, WorkspaceError> {
    let links = occurrence_links(model.all_actions());
    let occurrence_ids_by_plan = links.into_iter().fold(
        HashMap::<Uuid, Vec<Uuid>>::new(),
        |mut by_plan, (occurrence_id, (plan_id, _))| {
            by_plan.entry(plan_id).or_default().push(occurrence_id);
            by_plan
        },
    );
    let mut mirrors = Vec::new();
    let mut found_plans = HashSet::new();
    for resource in resources {
        let source = std::str::from_utf8(&resource.bytes)
            .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
        for plan in parse_ics(source, &resource.relative_path)? {
            let Some(occurrence_ids) = occurrence_ids_by_plan.get(&plan.plan.id) else {
                continue;
            };
            if !found_plans.insert(plan.plan.id) {
                return Err(WorkspaceError::Parse(format!(
                    "recurring Plan {} is present in more than one calendar resource",
                    plan.plan.id
                )));
            }
            for &action_id in occurrence_ids {
                mirrors.push(SyncMirrorResourceState {
                    action_id,
                    location: resource.location.clone(),
                    expected: ExpectedResource::Revision(resource.revision.clone()),
                    source: Some(source.to_owned()),
                    component_kind: plan.component_kind,
                });
            }
        }
    }
    Ok(mirrors)
}

fn sync_linked_one_off_resources(
    resources: &[CalendarResource],
    model: &DomainModel,
) -> Result<LinkedOneOffResources, WorkspaceError> {
    let mut actions_by_plan = HashMap::new();
    for action in model
        .all_actions()
        .into_iter()
        .filter(|action| action.external_occurrence_key.is_none())
    {
        let Some(plan_id) = action.plan_id else {
            continue;
        };
        if actions_by_plan.insert(plan_id, action.id).is_some() {
            return Err(WorkspaceError::Parse(format!(
                "one-off Plan {plan_id} is linked to more than one Action"
            )));
        }
    }

    let mut plans = Vec::new();
    let mut mirrors = Vec::new();
    let mut linked_plan_ids = HashSet::new();
    let mut linked_action_ids = HashSet::new();
    let mut unlinked = Vec::new();
    for resource in resources {
        let source = std::str::from_utf8(&resource.bytes)
            .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
        for plan in parse_ics(source, &resource.relative_path)? {
            if plan.plan.recurrence.is_none() {
                if !linked_plan_ids.insert(plan.plan.id) {
                    return Err(WorkspaceError::Parse(format!(
                        "one-off Plan {} is present in more than one calendar resource",
                        plan.plan.id
                    )));
                }
                if let Some(&action_id) = actions_by_plan.get(&plan.plan.id) {
                    if !linked_action_ids.insert(action_id) {
                        return Err(WorkspaceError::Parse(format!(
                            "Action {action_id} is linked to more than one one-off Plan resource"
                        )));
                    }
                    mirrors.push(SyncMirrorResourceState {
                        action_id,
                        location: resource.location.clone(),
                        expected: ExpectedResource::Revision(resource.revision.clone()),
                        source: Some(source.to_owned()),
                        component_kind: plan.component_kind,
                    });
                } else {
                    unlinked.push(ObservedOneOffPlan {
                        plan: plan.clone(),
                        plans_dir: resource
                            .relative_path
                            .parent()
                            .map(Path::to_path_buf)
                            .ok_or_else(|| {
                                WorkspaceError::InvalidPath(resource.relative_path.clone())
                            })?,
                        charter_name: resource.charter_name.clone(),
                        location: resource.location.clone(),
                        expected: ExpectedResource::Revision(resource.revision.clone()),
                        source: source.to_owned(),
                    });
                }
            }
            plans.push(plan);
        }
    }
    Ok(LinkedOneOffResources {
        plans,
        mirrors,
        plan_ids: linked_plan_ids,
        unlinked,
    })
}

fn action_projection_from_plan(
    action_id: Uuid,
    plan: &ICSPlan,
) -> Result<PlanActionProjection, WorkspaceError> {
    let uid = plan.plan.external_id.clone().ok_or_else(|| {
        WorkspaceError::Parse(format!("one-off Plan {} has no UID", plan.plan.id))
    })?;
    let task = plan.task_fields.as_ref();
    Ok(PlanActionProjection {
        id: action_id,
        uid,
        scheduled_at: plan.plan.dtstart,
        scheduled_end: plan.schedule_end,
        state: task.map_or(ActionState::NotStarted, |task| task.state),
        title: plan.plan.name.clone(),
        description: plan.plan.description.clone(),
        priority: task.and_then(|task| task.priority),
        contexts: task.and_then(|task| task.contexts.clone()),
        completed_at: task.and_then(|task| task.completed_at),
    })
}

fn sync_action_resources(
    workspace: &clearhead_core::workspace::Workspace,
    report: &SyncReport,
    mounts: &NativeWorkspaceMounts,
    mut resources: Vec<SyncActionResourceState>,
) -> Result<Vec<SyncActionResourceState>, WorkspaceError> {
    let mut actions_files = workspace
        .charters
        .iter()
        .filter_map(|charter| charter.actions_file.clone())
        .collect::<Vec<_>>();
    for import in &report.imports {
        let charter = workspace
            .charters
            .iter()
            .find(|charter| charter.plans_dir == import.plans_dir)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "calendar collection '{}' has no owning charter; run `clearhead doctor`",
                    import.plans_dir.display()
                ))
            })?;
        actions_files.push(sync_import_actions_file(charter, import));
    }
    actions_files.sort();
    actions_files.dedup();

    for actions_file in actions_files {
        if resources
            .iter()
            .any(|resource| resource.actions_file == actions_file)
        {
            continue;
        }
        let path = logical_path(&Path::new("charters").join(&actions_file))?;
        let location = ResourceLocation::workspace(path);
        let expected = expected_resource(mounts, &location)?;
        let sidecar_relative = sidecar_path(&actions_file);
        let sidecar_location = ResourceLocation::workspace(logical_path(
            &Path::new("charters").join(sidecar_relative),
        )?);
        let sidecar_expected = expected_resource(mounts, &sidecar_location)?;
        let sidecar_physical = mounts.physical_path(&sidecar_location)?;
        let sidecar = match std::fs::read_to_string(sidecar_physical) {
            Ok(source) => parse_sidecar(&source)?,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Default::default(),
            Err(error) => return Err(error.into()),
        };
        resources.push(SyncActionResourceState {
            actions_file,
            location,
            expected,
            sidecar_location,
            sidecar_expected,
            sidecar,
        });
    }
    Ok(resources)
}

fn sync_read_preconditions(
    mounts: &NativeWorkspaceMounts,
    inventory: &clearhead_core::workspace::resource::WorkspaceMounts<MountInventory>,
) -> Result<Vec<ResourcePrecondition>, WorkspaceError> {
    let mut preconditions = Vec::new();
    for path in inventory.workspace.files.paths() {
        let location = ResourceLocation::workspace(path.clone());
        let expected = expected_resource(mounts, &location)?;
        if expected == ExpectedResource::Missing {
            return Err(WorkspaceError::Actions(format!(
                "workspace resource disappeared during calendar sync: {location}"
            )));
        }
        preconditions.push(ResourcePrecondition {
            path: location,
            expected,
        });
    }
    Ok(preconditions)
}

fn expected_resource(
    mounts: &NativeWorkspaceMounts,
    location: &ResourceLocation,
) -> Result<ExpectedResource, WorkspaceError> {
    match std::fs::read(mounts.physical_path(location)?) {
        Ok(bytes) => Ok(ExpectedResource::Revision(super::revision(&bytes))),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(ExpectedResource::Missing),
        Err(error) => Err(error.into()),
    }
}

fn sync_plan_templates(
    workspace: &clearhead_core::workspace::Workspace,
    data_root: &Path,
) -> Result<Vec<SyncPlanTemplate>, WorkspaceError> {
    let scope = std::cell::LazyCell::new(|| {
        clearhead_core::workspace::predecessors::PredecessorScope::new(&workspace.charters)
    });
    let mut templates = Vec::new();
    for charter in &workspace.charters {
        let Some(actions_file) = &charter.actions_file else {
            continue;
        };
        let actions_path = data_root.join("charters").join(actions_file);
        let charter_dir = actions_path
            .parent()
            .unwrap_or_else(|| Path::new(data_root));
        for plan in &charter.plans {
            let Some(template_name) = plan.plan.template_name.as_deref() else {
                continue;
            };
            let Some(template_path) = crate::filesystem::templates::resolve_template(
                charter_dir,
                data_root,
                template_name,
            )?
            else {
                continue;
            };
            let steps =
                crate::filesystem::templates::read_template_actions(&template_path, &scope)?;
            let generated_ids = steps.actions.iter().map(|_| Uuid::now_v7()).collect();
            templates.push(SyncPlanTemplate {
                plan_id: plan.plan.id,
                steps: steps.actions,
                generated_ids,
            });
        }
    }
    Ok(templates)
}

fn calendar_relative_path(path: &WorkspacePath) -> Option<&str> {
    let relative = path.as_str().strip_prefix("plans/")?;
    if !relative.ends_with(".ics")
        || relative
            .split('/')
            .any(|component| component.starts_with('.'))
    {
        return None;
    }
    Some(relative)
}

/// Apply one projected-occurrence operation through a stale-guarded native batch.
pub fn apply_occurrence_op(
    workspace_root: &Path,
    plan_id: Uuid,
    occurrence_key: &str,
    op: &OccurrenceOp,
) -> Result<(), WorkspaceError> {
    apply_occurrence_op_result(workspace_root, plan_id, occurrence_key, op, false).map(|_| ())
}

/// Prepare a deviation and report its file, delivering only outside dry-run.
pub fn apply_occurrence_op_result(
    workspace_root: &Path,
    plan_id: Uuid,
    occurrence_key: &str,
    op: &OccurrenceOp,
    dry_run: bool,
) -> Result<Vec<String>, WorkspaceError> {
    let observation = observe_calendar_resources(workspace_root)?;
    let mut matched: Option<(&CalendarResource, ICSPlan)> = None;
    for resource in &observation.resources {
        let source = std::str::from_utf8(&resource.bytes)
            .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
        for plan in parse_ics(source, &resource.relative_path)? {
            if plan.plan.id != plan_id {
                continue;
            }
            if matched.is_some() {
                return Err(WorkspaceError::Parse(format!(
                    "recurring plan {plan_id} appears more than once in the plans vdir"
                )));
            }
            matched = Some((resource, plan));
        }
    }
    let Some((resource, plan)) = matched else {
        return Err(WorkspaceError::Parse(format!(
            "recurring plan {plan_id} not found in the plans vdir"
        )));
    };
    let uid = plan.plan.external_id.as_deref().ok_or_else(|| {
        WorkspaceError::Parse(format!("recurring plan {plan_id} has no UID to key on"))
    })?;
    let source = std::str::from_utf8(&resource.bytes)
        .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
    let rendered = render_occurrence_deviation(source, uid, occurrence_key, op)?;
    let preconditions = observation
        .resources
        .iter()
        .map(|resource| ResourcePrecondition {
            path: resource.location.clone(),
            expected: ExpectedResource::Revision(resource.revision.clone()),
        })
        .collect();
    let effects = EffectBatch::new(
        vec![Effect::Write {
            path: resource.location.clone(),
            bytes: rendered.into_bytes(),
        }],
        preconditions,
    )
    .map_err(|error| WorkspaceError::Actions(error.to_string()))?;

    let files = vec![
        observation
            .mounts
            .physical_path(&resource.location)?
            .display()
            .to_string(),
    ];
    if dry_run {
        return Ok(files);
    }
    if observation.mounts.inventory()?.workspace != observation.inventory {
        return Err(WorkspaceError::Actions(
            "plans vdir changed before occurrence delivery".into(),
        ));
    }
    crate::filesystem::validate_preconditions(&observation.mounts, effects.preconditions())?;
    crate::filesystem::execute_effects(&observation.mounts, effects.effects())?;
    Ok(files)
}

/// Normalize foreign recurring-master roll-forwards in one mounted transaction.
pub fn sync_master_rollforwards(workspace_root: &Path) -> Result<usize, WorkspaceError> {
    let observation = observe_calendar_resources(workspace_root)?;
    let plans_root = observation.mounts.plans_root();
    let store_path = observation.mounts.workspace.join("sync/plans.json");
    let store_location =
        ResourceLocation::workspace(WorkspacePath::new("sync/plans.json").unwrap());
    let (store_source, store_expected) = match std::fs::read(&store_path) {
        Ok(bytes) => (
            Some(
                std::str::from_utf8(&bytes)
                    .map_err(|error| WorkspaceError::Parse(error.to_string()))?
                    .to_owned(),
            ),
            ExpectedResource::Revision(crate::filesystem::mounts::content_revision(&bytes)),
        ),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            (None, ExpectedResource::Missing)
        }
        Err(error) => return Err(error.into()),
    };
    let store = decode_plans_sync_store(store_source.as_deref(), &plans_root)?;
    let resources = observation
        .resources
        .iter()
        .map(|resource| {
            Ok(PlanResourceState {
                location: resource.location.clone(),
                source: std::str::from_utf8(&resource.bytes)
                    .map_err(|error| WorkspaceError::Parse(error.to_string()))?
                    .to_owned(),
                expected: ExpectedResource::Revision(resource.revision.clone()),
            })
        })
        .collect::<Result<Vec<_>, WorkspaceError>>()?;
    let (batch, recorded) =
        prepare_master_rollforwards(store, store_location, store_expected, &resources)?;

    if observation.mounts.inventory()?.workspace != observation.inventory {
        return Err(WorkspaceError::Actions(
            "plans vdir changed before roll-forward delivery".into(),
        ));
    }
    super::deliver(&observation.mounts, &batch)?;
    Ok(recorded)
}

fn absolute_path(path: &Path) -> Result<PathBuf, WorkspaceError> {
    if path.is_absolute() {
        Ok(path.to_path_buf())
    } else {
        Ok(std::env::current_dir()?.join(path))
    }
}

fn logical_path(path: &Path) -> Result<WorkspacePath, WorkspaceError> {
    let logical = path
        .components()
        .map(|component| component.as_os_str().to_str())
        .collect::<Option<Vec<_>>>()
        .ok_or_else(|| WorkspaceError::InvalidPath(path.to_path_buf()))?
        .join("/");
    WorkspacePath::new(logical).map_err(|_| WorkspaceError::InvalidPath(path.to_path_buf()))
}

fn mutation_target(
    workspace_root: &Path,
    target: &Path,
) -> Result<(NativeWorkspaceMounts, ResourceLocation, PathBuf), WorkspaceError> {
    let target = absolute_path(target)?;
    let mounts = NativeWorkspaceMounts::resolve(workspace_root);
    if let Ok(relative) = target.strip_prefix(&mounts.workspace) {
        let location = ResourceLocation::workspace(logical_path(relative)?);
        return Ok((mounts, location, target));
    }

    // Loose `--file`: preserve exactly the named file and use its parent only as
    // an invocation-scoped external mount. No charter/vdir hierarchy is inferred.
    let parent = target
        .parent()
        .ok_or_else(|| WorkspaceError::InvalidPath(target.clone()))?;
    let file_name = target
        .file_name()
        .ok_or_else(|| WorkspaceError::InvalidPath(target.clone()))?;
    let mounts = NativeWorkspaceMounts::with_loose_plans(workspace_root, parent);
    let location = ResourceLocation::external_plans(logical_path(Path::new(file_name))?);
    Ok((mounts, location, target))
}

/// The vdir metadata file that names a collection for calendar clients.
pub const COLLECTION_DISPLAYNAME_FILE: &str = "displayname";

/// (Re)write the vdir `displayname` metadata for every materialized charter
/// collection, returning how many files were written or refreshed.
///
/// A collection directory is a stable path key (`plans/next`,
/// `plans/work-feature`), so the human-readable name belongs in the vdir
/// metadata file that calendar clients and `vdirsyncer metasync` read rather
/// than in the folder name. The name is the charter's alias; a charter without
/// one is skipped, since the folder name is then the only name available.
///
/// Only collections that already exist are named: writing metadata must never
/// bring an empty collection into being.
pub fn write_collection_displaynames(workspace_root: &Path) -> Result<usize, WorkspaceError> {
    let plans_root = crate::filesystem::mounts::plans_root(workspace_root);
    let mut refreshed = 0;
    for charter in crate::filesystem::mounts::read_workspace(workspace_root)?.charters {
        let Some(alias) = charter.alias.as_deref() else {
            continue;
        };
        let directory = plans_root.join(&charter.plans_dir);
        if !directory.is_dir() {
            continue;
        }
        let path = directory.join(COLLECTION_DISPLAYNAME_FILE);
        if std::fs::read_to_string(&path).ok().as_deref() == Some(alias) {
            continue;
        }
        crate::filesystem::durability::atomic_write(&path, alias)?;
        refreshed += 1;
    }
    Ok(refreshed)
}

/// Write one Plan through the mounted, stale-guarded native effect boundary.
pub fn write_plan_file(
    workspace_root: &Path,
    path: &Path,
    plan: &Plan,
    component_kind: PlanComponentKind,
) -> Result<(), WorkspaceError> {
    let (mounts, location, target) = mutation_target(workspace_root, path)?;
    let (source, expected) = match std::fs::read(&target) {
        Ok(bytes) => {
            let source = std::str::from_utf8(&bytes)
                .map_err(|error| WorkspaceError::Parse(error.to_string()))?
                .to_owned();
            (
                Some(source),
                ExpectedResource::Revision(crate::filesystem::mounts::content_revision(&bytes)),
            )
        }
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            (None, ExpectedResource::Missing)
        }
        Err(error) => return Err(error.into()),
    };
    let rendered = render_plan_resource_with_component(source.as_deref(), plan, component_kind)?;
    let effects = EffectBatch::new(
        vec![Effect::Write {
            path: location.clone(),
            bytes: rendered.into_bytes(),
        }],
        vec![ResourcePrecondition {
            path: location,
            expected,
        }],
    )
    .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    crate::filesystem::validate_preconditions(&mounts, effects.preconditions())?;
    crate::filesystem::execute_effects(&mounts, effects.effects())
}

/// Delete one explicitly selected Plan resource through durable removal.
pub fn delete_plan_file(workspace_root: &Path, path: &Path) -> Result<(), WorkspaceError> {
    let (mounts, location, target) = mutation_target(workspace_root, path)?;
    let bytes = std::fs::read(&target)?;
    let effects = EffectBatch::new(
        vec![Effect::Remove {
            path: location.clone(),
        }],
        vec![ResourcePrecondition {
            path: location,
            expected: ExpectedResource::Revision(crate::filesystem::mounts::content_revision(
                &bytes,
            )),
        }],
    )
    .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    crate::filesystem::validate_preconditions(&mounts, effects.preconditions())?;
    crate::filesystem::execute_effects(&mounts, effects.effects())
}

/// Read and parse one explicitly named calendar file.
///
/// This is the loose `--file` lane: the caller's path is preserved and no vdir
/// hierarchy is inferred or imposed.
pub fn read_ics_file(path: &Path) -> Result<Vec<ICSPlan>, WorkspaceError> {
    let content = std::fs::read_to_string(path)?;
    parse_ics(&content, path)
}

/// Native location of the machine-local plans merge-base store.
pub fn plans_sync_store_path(workspace_root: &Path) -> PathBuf {
    NativeWorkspaceMounts::resolve(workspace_root)
        .workspace
        .join("sync/plans.json")
}

/// Read and decode the plans merge-base store for the effective physical vdir.
pub fn read_plans_sync_store(
    workspace_root: &Path,
    plans_root: &Path,
) -> Result<PlansSyncStore, WorkspaceError> {
    let path = plans_sync_store_path(workspace_root);
    let content = match std::fs::read_to_string(path) {
        Ok(content) => Some(content),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
        Err(error) => return Err(error.into()),
    };
    decode_plans_sync_store(content.as_deref(), plans_root)
}

#[cfg(test)]
mod tests {
    use super::*;
    use chrono::Timelike;

    const PLAN: &str = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:weekly@example.com\r\nSUMMARY:Weekly\r\nDTSTART:20260821T120000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";

    #[test]
    fn collection_displaynames_come_from_the_charter_alias() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let charters = project.join(".clearhead/charters");
        std::fs::create_dir_all(&charters).unwrap();
        std::fs::write(
            charters.join("work.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c1\nalias: work\n---\n# Work\n",
        )
        .unwrap();
        std::fs::write(charters.join("work.actions"), "").unwrap();
        // No alias, and a collection that was never materialized.
        std::fs::write(
            charters.join("anon.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c2\n---\n# Anonymous\n",
        )
        .unwrap();
        std::fs::write(charters.join("anon.actions"), "").unwrap();

        let plans = project.join(".clearhead/plans");
        std::fs::create_dir_all(plans.join("work")).unwrap();

        assert_eq!(write_collection_displaynames(&project).unwrap(), 1);
        assert_eq!(
            std::fs::read_to_string(plans.join("work/displayname")).unwrap(),
            "work"
        );
        // A charter without an alias is not named, and metadata never brings a
        // collection into being.
        assert!(!plans.join("anon").exists());

        // Idempotent once it matches.
        assert_eq!(write_collection_displaynames(&project).unwrap(), 0);

        // A rename refreshes the display name, not the collection path.
        std::fs::write(
            charters.join("work.md"),
            "---\nid: 01951111-0000-7000-8000-0000000000c1\nalias: labor\n---\n# Work\n",
        )
        .unwrap();
        assert_eq!(write_collection_displaynames(&project).unwrap(), 1);
        assert_eq!(
            std::fs::read_to_string(plans.join("work/displayname")).unwrap(),
            "labor"
        );
    }

    #[test]
    fn missing_sync_store_uses_the_effective_projection_root() {
        let temp = tempfile::tempdir().unwrap();
        let plans = temp.path().join("vdir");
        let store = read_plans_sync_store(temp.path(), &plans).unwrap();
        assert_eq!(store.plans_root, plans);
        assert!(store.actions.is_empty());
    }

    #[test]
    fn occurrence_write_targets_the_plans_vdir() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let plan_file = plans_root.join("next/weekly.ics");
        std::fs::create_dir_all(project.join(".clearhead/charters")).unwrap();
        std::fs::create_dir_all(plan_file.parent().unwrap()).unwrap();
        std::fs::write(&plan_file, PLAN).unwrap();
        let plan_id =
            clearhead_core::workspace::calendar::ics::plan_id_from_ics_uid("weekly@example.com");

        apply_occurrence_op(&project, plan_id, "20260821T120000Z", &OccurrenceOp::Skip).unwrap();

        let rendered = std::fs::read_to_string(&plan_file).unwrap();
        assert!(rendered.contains("EXDATE:20260821T120000Z"));
    }

    #[test]
    fn sync_commits_action_mirror_and_store_together() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(plans_root.join("inbox")).unwrap();
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b68212619a").unwrap();
        std::fs::write(
            &actions,
            format!("[ ] Sync me @2026-04-28T10:00 #{action_id}\n"),
        )
        .unwrap();

        let result = sync_calendar(&project, None).unwrap();

        assert_eq!(result.applied.take_action, 1);
        let mirror = plans_root.join("inbox").join(format!("{action_id}.ics"));
        assert!(
            std::fs::read_to_string(mirror)
                .unwrap()
                .contains("SUMMARY:Sync me")
        );
        assert!(plans_sync_store_path(&project).exists());
    }

    #[test]
    fn sync_patches_multiple_owned_vtodos_in_one_resource() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let calendar = plans_root.join("inbox/shared.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(calendar.parent().unwrap()).unwrap();
        let first = "019baaec-00b6-7991-be34-94b68212619a";
        let second = "019baaec-00b6-7991-be34-94b68212619b";
        std::fs::write(
            &actions,
            format!(
                "[ ] First @2026-04-20T10:00:00+00:00 #{first}\n[ ] Second @2026-04-20T11:00:00+00:00 #{second}\n"
            ),
        )
        .unwrap();
        std::fs::write(
            &calendar,
            format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{first}\r\nSUMMARY:First\r\nDTSTART:20260420T100000Z\r\nSTATUS:NEEDS-ACTION\r\nEND:VTODO\r\nBEGIN:VTODO\r\nUID:{second}\r\nSUMMARY:Second\r\nDTSTART:20260420T110000Z\r\nSTATUS:NEEDS-ACTION\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"
            ),
        )
        .unwrap();
        sync_calendar(&project, None).unwrap();
        let sidecar = std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json"))
            .unwrap_or_else(|_| "MISSING".into());
        assert!(sidecar.contains(first), "{sidecar}");
        assert!(sidecar.contains(second), "{sidecar}");

        std::fs::write(
            &actions,
            format!(
                "[ ] First changed @2026-04-20T10:00:00+00:00 #{first}\n[ ] Second changed @2026-04-20T11:00:00+00:00 #{second}\n"
            ),
        )
        .unwrap();
        let result = sync_calendar(&project, None).unwrap();

        assert_eq!(result.applied.take_action, 2);
        let rendered = std::fs::read_to_string(calendar).unwrap();
        assert!(rendered.contains("SUMMARY:First changed"));
        assert!(rendered.contains("SUMMARY:Second changed"));
        assert_eq!(rendered.matches("BEGIN:VCALENDAR").count(), 1);
    }

    fn write_plan_link_sidecar(actions: &Path, action_id: Uuid, uid: &str) {
        let sidecar = actions.parent().unwrap().join(".inbox.json");
        std::fs::write(
            sidecar,
            format!(r#"{{"actions":{{"{action_id}":{{"plan":{{"uid":"{uid}"}}}}}}}}"#),
        )
        .unwrap();
    }

    #[test]
    fn unlinked_vevent_adopts_native_action_and_is_idempotent() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let calendar = plans_root.join("inbox/event.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(calendar.parent().unwrap()).unwrap();
        std::fs::write(&actions, "").unwrap();
        std::fs::write(
            &calendar,
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:new@example.com\r\nSUMMARY:New\r\nDTSTART:20260420T100000Z\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n",
        )
        .unwrap();

        let result = sync_calendar(&project, None).unwrap();

        assert_eq!(result.applied.take_calendar, 1);
        let adopted = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(adopted.len(), 1);
        assert_eq!(adopted[0].name, "New");
        assert_eq!(adopted[0].state, ActionState::NotStarted);
        assert_eq!(adopted[0].id.get_version_num(), 7);
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert_eq!(
            sidecar.actions[&adopted[0].id.to_string()]
                .plan
                .as_ref()
                .unwrap()
                .uid,
            "new@example.com"
        );
        assert!(calendar.exists(), "transport-selected path is retained");

        sync_calendar(&project, None).unwrap();
        assert_eq!(
            parse_actions(&std::fs::read_to_string(actions).unwrap())
                .unwrap()
                .len(),
            1
        );
    }

    #[test]
    fn scheduled_action_creates_configured_vevent_with_link_and_bases() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(plans_root.join("inbox")).unwrap();
        let id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261a1").unwrap();
        std::fs::write(
            &actions,
            format!("[ ] Focus $Local detail$ @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !2 +deep #{id}\n"),
        )
        .unwrap();

        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();

        let resource = plans_root.join(format!("inbox/{id}.ics"));
        let rendered = std::fs::read_to_string(&resource).unwrap();
        assert!(rendered.contains("BEGIN:VEVENT"));
        assert!(!rendered.contains("BEGIN:VTODO"));
        assert!(rendered.contains("UID:019baaec-00b6-7991-be34-94b6821261a1"));
        assert!(rendered.contains("SUMMARY:Focus"));
        assert!(rendered.contains("DESCRIPTION:Local detail"));
        assert!(!rendered.contains("PRIORITY:2"));
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert_eq!(
            sidecar.actions[&id.to_string()].plan.as_ref().unwrap().uid,
            id.to_string()
        );
        let store = read_plans_sync_store(&project, &plans_root).unwrap();
        assert_eq!(
            store
                .field_bases::<String>(clearhead_core::workspace::calendar::sync_store::UID_FIELD,)
                .unwrap()[&id],
            id.to_string()
        );

        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();
        assert_eq!(read_calendar_resources(&project).unwrap().len(), 1);
    }

    #[test]
    fn scheduled_action_creates_full_profile_vtodo() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(plans_root.join("inbox")).unwrap();
        let id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261a2").unwrap();
        std::fs::write(
            &actions,
            format!("[-] Focus $Local detail$ @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !2 +deep #{id}\n"),
        )
        .unwrap();

        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();

        let rendered = std::fs::read_to_string(plans_root.join(format!("inbox/{id}.ics"))).unwrap();
        assert!(rendered.contains("BEGIN:VTODO"));
        assert!(rendered.contains("STATUS:IN-PROCESS"));
        assert!(rendered.contains("PRIORITY:2"));
        assert!(rendered.contains("CATEGORIES:deep"));
        assert!(rendered.contains("DESCRIPTION:Local detail"));
    }

    #[test]
    fn arbitrary_uid_vtodo_adopts_native_action_with_full_profile() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let resource = plans_root.join("inbox/transport-name.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(resource.parent().unwrap()).unwrap();
        std::fs::write(&actions, "").unwrap();
        std::fs::write(
            &resource,
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:peer-owned@example.com\r\nSUMMARY:Peer task\r\nDESCRIPTION:Peer detail\r\nDTSTART:20260420T100000Z\r\nDUE:20260420T110000Z\r\nSTATUS:IN-PROCESS\r\nPRIORITY:3\r\nCATEGORIES:home,phone\r\nX-VENDOR-KEEP:yes\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
        )
        .unwrap();

        sync_calendar(&project, None).unwrap();

        let adopted = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(adopted.len(), 1);
        let action = &adopted[0];
        assert_eq!(action.id.get_version_num(), 7);
        assert_eq!(action.name, "Peer task");
        assert_eq!(action.description.as_deref(), Some("Peer detail"));
        assert_eq!(action.state, ActionState::InProgress);
        assert_eq!(action.priority, Some(3));
        assert_eq!(
            action.contexts.as_deref(),
            Some(["home".to_string(), "phone".to_string()].as_slice())
        );
        assert!(resource.exists());
        assert!(
            std::fs::read_to_string(&resource)
                .unwrap()
                .contains("X-VENDOR-KEEP:yes")
        );
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert_eq!(
            sidecar.actions[&action.id.to_string()]
                .plan
                .as_ref()
                .unwrap()
                .uid,
            "peer-owned@example.com"
        );

        sync_calendar(&project, None).unwrap();
        assert_eq!(
            parse_actions(&std::fs::read_to_string(actions).unwrap())
                .unwrap()
                .len(),
            1
        );
    }

    #[test]
    fn uuid_uid_migration_links_same_charter_action_without_duplicate() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261a3").unwrap();
        let resource = plans_root.join("inbox/legacy.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(resource.parent().unwrap()).unwrap();
        std::fs::write(
            &actions,
            format!("[ ] Existing @2026-04-20T10:00:00+00:00 #{id}\n"),
        )
        .unwrap();
        std::fs::write(
            &resource,
            format!("BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{id}\r\nSUMMARY:Existing\r\nDTSTART:20260420T100000Z\r\nSTATUS:NEEDS-ACTION\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"),
        )
        .unwrap();

        sync_calendar(&project, None).unwrap();

        let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(parsed.len(), 1);
        assert_eq!(parsed[0].id, id);
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert_eq!(
            sidecar.actions[&id.to_string()].plan.as_ref().unwrap().uid,
            id.to_string()
        );
        assert!(resource.exists());
    }

    #[test]
    fn arbitrary_uid_migration_reuses_projection_store_evidence() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let resource = plans_root.join("inbox/legacy.ics");
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261a4").unwrap();
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(resource.parent().unwrap()).unwrap();
        std::fs::write(
            &actions,
            format!("[ ] Existing @2026-04-20T10:00:00+00:00 #{action_id}\n"),
        )
        .unwrap();
        std::fs::write(
            &resource,
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:legacy@example.com\r\nSUMMARY:Existing\r\nDTSTART:20260420T100000Z\r\nSTATUS:NEEDS-ACTION\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
        )
        .unwrap();
        let mut store = PlansSyncStore::new(&plans_root);
        store
            .stamp(
                action_id,
                clearhead_core::workspace::calendar::sync_store::UID_FIELD,
                &"legacy@example.com",
            )
            .unwrap();
        let store_path = project.join(".clearhead/sync/plans.json");
        std::fs::create_dir_all(store_path.parent().unwrap()).unwrap();
        std::fs::write(
            &store_path,
            clearhead_core::workspace::calendar::sync_store::encode_plans_sync_store(&store)
                .unwrap(),
        )
        .unwrap();

        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();

        let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(parsed.len(), 1);
        assert_eq!(parsed[0].id, action_id);
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert_eq!(
            sidecar.actions[&action_id.to_string()]
                .plan
                .as_ref()
                .unwrap()
                .uid,
            "legacy@example.com"
        );
    }

    #[test]
    fn configured_codec_migration_is_atomic_idempotent_and_seeds_vtodo_profile() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261a5").unwrap();
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(plans_root.join("inbox")).unwrap();
        std::fs::write(
            &actions,
            format!("[-] Focus $Detail$ @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !3 +deep #{action_id}\n"),
        )
        .unwrap();
        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();
        let resource = plans_root.join(format!("inbox/{action_id}.ics"));
        let source = std::fs::read_to_string(&resource)
            .unwrap()
            .replace("END:VTODO", "X-VENDOR-KEEP:yes\r\nEND:VTODO");
        std::fs::write(&resource, source).unwrap();

        let preview =
            preview_calendar_sync_with_component(&project, None, PlanComponentKind::VEvent)
                .unwrap();
        assert!(
            preview
                .report
                .warnings
                .iter()
                .any(|value| value.contains("migrate 1"))
        );
        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();
        let event = std::fs::read_to_string(&resource).unwrap();
        assert!(event.contains("BEGIN:VEVENT"));
        assert!(!event.contains("BEGIN:VTODO"));
        assert!(event.contains("X-VENDOR-KEEP:yes"));
        assert_eq!(
            parse_actions(&std::fs::read_to_string(&actions).unwrap())
                .unwrap()
                .len(),
            1
        );

        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();
        let todo = std::fs::read_to_string(&resource).unwrap();
        assert!(todo.contains("BEGIN:VTODO"));
        assert!(todo.contains("STATUS:IN-PROCESS"));
        assert!(todo.contains("PRIORITY:3"));
        assert!(todo.contains("CATEGORIES:deep"));
        assert!(todo.contains("X-VENDOR-KEEP:yes"));
        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();
        assert_eq!(std::fs::read_to_string(&resource).unwrap(), todo);
    }

    #[test]
    fn recurring_vevent_moves_roundtrip_through_the_materialized_action() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let resource = plans_root.join("inbox/series.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(resource.parent().unwrap()).unwrap();
        std::fs::write(&actions, "").unwrap();
        let now = Local::now()
            .with_timezone(&chrono::Utc)
            .with_nanosecond(0)
            .unwrap()
            .with_second(0)
            .unwrap();
        let anchor = now + chrono::Duration::hours(1);
        let key = anchor.format("%Y%m%dT%H%M%SZ").to_string();
        std::fs::write(
            &resource,
            format!("BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:series@example.com\r\nSUMMARY:Series\r\nDTSTART:{key}\r\nRRULE:FREQ=DAILY\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"),
        )
        .unwrap();
        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();
        let initial = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(initial.len(), 1);
        let occurrence_id = initial[0].id;

        let calendar_move = anchor + chrono::Duration::hours(2);
        let calendar_move_text = calendar_move.format("%Y%m%dT%H%M%SZ");
        let source = std::fs::read_to_string(&resource)
            .unwrap()
            .replace(
                "END:VCALENDAR",
                &format!("BEGIN:VEVENT\r\nUID:series@example.com\r\nRECURRENCE-ID:{key}\r\nSUMMARY:Series\r\nDTSTART:{calendar_move_text}\r\nEND:VEVENT\r\nEND:VCALENDAR"),
            );
        std::fs::write(&resource, source).unwrap();
        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();
        let pulled = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(pulled[0].id, occurrence_id);
        assert_eq!(
            clearhead_core::domain::time::planned_start(pulled[0].planned.as_ref())
                .unwrap()
                .with_timezone(&chrono::Utc),
            calendar_move
        );

        let action_move = calendar_move + chrono::Duration::hours(1);
        std::fs::write(
            &actions,
            format!(
                "[ ] Series @{} #{occurrence_id}\n",
                action_move.to_rfc3339()
            ),
        )
        .unwrap();
        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();
        let rendered = std::fs::read_to_string(&resource).unwrap();
        assert_eq!(rendered.matches(&format!("RECURRENCE-ID:{key}")).count(), 1);
        assert!(rendered.contains(&format!("DTSTART:{}", action_move.format("%Y%m%dT%H%M%SZ"))));
    }

    #[test]
    fn recurring_vtodo_terminal_pull_snapshots_lineage_and_advances_once() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let resource = plans_root.join("inbox/series.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(resource.parent().unwrap()).unwrap();
        std::fs::write(&actions, "").unwrap();
        let anchor = Local::now()
            .with_timezone(&chrono::Utc)
            .with_nanosecond(0)
            .unwrap()
            .with_second(0)
            .unwrap()
            + chrono::Duration::hours(1);
        let key = anchor.format("%Y%m%dT%H%M%SZ").to_string();
        std::fs::write(
            &resource,
            format!("BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:series-task@example.com\r\nSUMMARY:Series task\r\nDTSTART:{key}\r\nRRULE:FREQ=DAILY\r\nSTATUS:NEEDS-ACTION\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"),
        )
        .unwrap();
        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();
        let first = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        let completed_id = first[0].id;
        let completed_at = (anchor + chrono::Duration::minutes(5))
            .format("%Y%m%dT%H%M%SZ")
            .to_string();
        let source = std::fs::read_to_string(&resource)
            .unwrap()
            .replace(
                "END:VCALENDAR",
                &format!("BEGIN:VTODO\r\nUID:series-task@example.com\r\nRECURRENCE-ID:{key}\r\nSUMMARY:Series task\r\nDTSTART:{key}\r\nSTATUS:COMPLETED\r\nCOMPLETED:{completed_at}\r\nEND:VTODO\r\nEND:VCALENDAR"),
            );
        std::fs::write(&resource, source).unwrap();

        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();

        let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(
            parsed
                .iter()
                .filter(|action| action.id == completed_id)
                .count(),
            1
        );
        assert_eq!(
            parsed
                .iter()
                .find(|action| action.id == completed_id)
                .unwrap()
                .state,
            ActionState::Completed
        );
        assert_eq!(
            parsed
                .iter()
                .filter(|action| action.state == ActionState::NotStarted)
                .count(),
            1,
            "exactly one next token is stamped"
        );
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert!(matches!(
            &sidecar.actions[&completed_id.to_string()].occurrence,
            Some(clearhead_core::workspace::sidecar::OccurrenceLineage::Legacy(snapshot))
                if snapshot.occurrence_key == key
        ));
        assert!(
            sidecar.actions[&completed_id.to_string()].plan.is_none(),
            "the frozen snapshot replaces the live link"
        );
        let model = crate::filesystem::load_domain_model(&project).unwrap();
        assert_eq!(occurrence_links(model.all_actions()).len(), 1);

        sync_calendar_with_component(&project, None, PlanComponentKind::VTodo).unwrap();
        assert_eq!(
            parse_actions(&std::fs::read_to_string(&actions).unwrap())
                .unwrap()
                .len(),
            2,
            "repeat sync does not advance twice"
        );
    }

    #[test]
    fn action_schedule_clearing_removes_and_unlinks_both_codecs() {
        for (index, component_kind) in [PlanComponentKind::VEvent, PlanComponentKind::VTodo]
            .into_iter()
            .enumerate()
        {
            let temp = tempfile::tempdir().unwrap();
            let project = temp.path().join("project");
            let plans_root = project.join(".clearhead/plans");
            let actions = project.join(".clearhead/charters/inbox.actions");
            std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
            std::fs::create_dir_all(plans_root.join("inbox")).unwrap();
            let action_id =
                Uuid::parse_str(&format!("019baaec-00b6-7991-be34-94b6821261d{index}")).unwrap();
            std::fs::write(
                &actions,
                format!(
                    "[ ] Clear me @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !2 +local #{action_id}\n"
                ),
            )
            .unwrap();
            sync_calendar_with_component(&project, None, component_kind).unwrap();
            let resource = plans_root.join(format!("inbox/{action_id}.ics"));
            assert!(resource.exists());

            std::fs::write(&actions, format!("[ ] Clear me !2 +local #{action_id}\n")).unwrap();
            sync_calendar_with_component(&project, None, component_kind).unwrap();

            assert!(!resource.exists());
            let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
            assert_eq!(parsed[0].id, action_id);
            assert!(
                clearhead_core::domain::time::planned_start(parsed[0].planned.as_ref()).is_none()
            );
            assert!(parsed[0].due_date.is_none());
            assert_eq!(parsed[0].priority, Some(2));
            let sidecar = parse_sidecar(
                &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
            )
            .unwrap();
            assert!(!sidecar.actions.contains_key(&action_id.to_string()));
            assert!(
                !read_plans_sync_store(&project, &plans_root)
                    .unwrap()
                    .actions
                    .contains_key(&action_id)
            );

            sync_calendar_with_component(&project, None, component_kind).unwrap();
            assert!(!resource.exists());
        }
    }

    #[test]
    fn linked_vevent_peer_retitle_and_move_land_on_action() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let calendar = plans_root.join("inbox/event.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(calendar.parent().unwrap()).unwrap();
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b68212619a").unwrap();
        let uid = "foreign-event@example.com";
        std::fs::write(
            &actions,
            format!(
                "[ ] Local title @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !1 +local #{action_id}\n"
            ),
        )
        .unwrap();
        write_plan_link_sidecar(&actions, action_id, uid);
        let initial = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Local title\r\nDTSTART:20260420T100000Z\r\nDTEND:20260420T110000Z\r\nX-VENDOR-KEEP:yes\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
        );
        std::fs::write(&calendar, &initial).unwrap();
        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();

        std::fs::write(
            &calendar,
            initial
                .replace("SUMMARY:Local title", "SUMMARY:Peer renamed")
                .replace("20260420T100000Z", "20260421T120000Z")
                .replace("20260420T110000Z", "20260421T130000Z"),
        )
        .unwrap();
        let result =
            sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();

        assert_eq!(result.applied.take_calendar, 1);
        let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(parsed.len(), 1);
        assert_eq!(parsed[0].id, action_id);
        assert_eq!(parsed[0].name, "Peer renamed");
        assert_eq!(
            parsed[0].state,
            clearhead_core::domain::ActionState::NotStarted
        );
        assert_eq!(parsed[0].priority, Some(1));
        assert_eq!(
            parsed[0].contexts.as_deref(),
            Some(["local".to_string()].as_slice())
        );
        assert_eq!(
            clearhead_core::domain::time::planned_start(parsed[0].planned.as_ref())
                .unwrap()
                .with_timezone(&chrono::Utc)
                .format("%Y%m%dT%H%M%SZ")
                .to_string(),
            "20260421T120000Z"
        );
        let rendered = std::fs::read_to_string(calendar).unwrap();
        assert!(rendered.contains("SUMMARY:Peer renamed"));
        assert!(rendered.contains("X-VENDOR-KEEP:yes"));
    }

    #[test]
    fn linked_vevent_local_rename_reaches_calendar() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let calendar = project.join(".clearhead/plans/inbox/event.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(calendar.parent().unwrap()).unwrap();
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b68212619c").unwrap();
        let uid = "foreign-event@example.com";
        let line =
            |name: &str| format!("[ ] {name} $Notes$ @2026-04-20T10:00:00+00:00 #{action_id}\n");
        std::fs::write(&actions, line("Local title")).unwrap();
        write_plan_link_sidecar(&actions, action_id, uid);
        std::fs::write(
            &calendar,
            format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Local title\r\nDESCRIPTION:Notes\r\nDTSTART:20260420T100000Z\r\nX-VENDOR-KEEP:yes\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
            ),
        )
        .unwrap();
        sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();

        std::fs::write(&actions, line("Local rename")).unwrap();
        let result =
            sync_calendar_with_component(&project, None, PlanComponentKind::VEvent).unwrap();

        assert_eq!(result.applied.take_action, 1);
        assert_eq!(result.applied.conflict, 0);
        let rendered = std::fs::read_to_string(calendar).unwrap();
        assert!(rendered.contains("SUMMARY:Local rename"), "{rendered}");
        assert!(rendered.contains("DESCRIPTION:Notes"), "{rendered}");
        assert!(rendered.contains("X-VENDOR-KEEP:yes"), "{rendered}");
    }

    #[test]
    fn linked_vtodo_peer_edit_updates_full_profile_without_reidentifying_action() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        let calendar = plans_root.join("inbox/task.ics");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(calendar.parent().unwrap()).unwrap();
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b68212619b").unwrap();
        let uid = "foreign-task@example.com";
        std::fs::write(
            &actions,
            format!(
                "[ ] Base title $Base description$ @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !5 +base #{action_id}\n"
            ),
        )
        .unwrap();
        write_plan_link_sidecar(&actions, action_id, uid);
        let initial = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{uid}\r\nSUMMARY:Base title\r\nDESCRIPTION:Base description\r\nDTSTART:20260420T100000Z\r\nDUE:20260420T110000Z\r\nSTATUS:NEEDS-ACTION\r\nPRIORITY:5\r\nCATEGORIES:base\r\nX-VENDOR-KEEP:yes\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"
        );
        std::fs::write(&calendar, &initial).unwrap();
        sync_calendar(&project, None).unwrap();

        let edited = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{uid}\r\nSUMMARY:Calendar title\r\nDESCRIPTION:Calendar description\r\nDTSTART:20260421T120000Z\r\nDUE:20260421T130000Z\r\nSTATUS:IN-PROCESS\r\nPRIORITY:2\r\nCATEGORIES:calendar,home\r\nX-VENDOR-KEEP:yes\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"
        );
        std::fs::write(&calendar, edited).unwrap();
        let result = sync_calendar(&project, None).unwrap();

        assert_eq!(result.applied.take_calendar, 1);
        let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(parsed.len(), 1);
        let action = &parsed[0];
        assert_eq!(action.id, action_id);
        assert_eq!(action.name, "Calendar title");
        assert_eq!(action.description.as_deref(), Some("Calendar description"));
        assert_eq!(
            action.state,
            clearhead_core::domain::ActionState::InProgress
        );
        assert_eq!(action.priority, Some(2));
        assert_eq!(
            action.contexts.as_deref(),
            Some(["calendar".to_string(), "home".to_string()].as_slice())
        );
        assert_eq!(
            clearhead_core::domain::time::planned_start(action.planned.as_ref())
                .unwrap()
                .with_timezone(&chrono::Utc)
                .format("%Y%m%dT%H%M%SZ")
                .to_string(),
            "20260421T120000Z"
        );
        assert!(
            std::fs::read_to_string(calendar)
                .unwrap()
                .contains("X-VENDOR-KEEP:yes")
        );
    }

    #[test]
    fn calendar_sync_folds_rollforward_into_its_batch() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let plan_file = plans_root.join("next/weekly.ics");
        let actions = project.join(".clearhead/charters/next.actions");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(plan_file.parent().unwrap()).unwrap();
        std::fs::write(&actions, "").unwrap();
        std::fs::write(&plan_file, PLAN).unwrap();

        assert_eq!(sync_calendar(&project, None).unwrap().rolled_forward, 0);
        let advanced = PLAN.replace("20260821T120000Z", "20260828T120000Z");
        std::fs::write(&plan_file, advanced).unwrap();

        let result = sync_calendar(&project, None).unwrap();

        assert_eq!(result.rolled_forward, 1);
        let rendered = std::fs::read_to_string(&plan_file).unwrap();
        assert!(rendered.contains("DTSTART:20260821T120000Z"));
        assert!(rendered.contains("RECURRENCE-ID:20260821T120000Z"));
        assert!(plans_sync_store_path(&project).exists());
    }

    #[test]
    fn roll_forward_and_store_commit_together() {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let plan_file = plans_root.join("next/weekly.ics");
        std::fs::create_dir_all(project.join(".clearhead/charters")).unwrap();
        std::fs::create_dir_all(plan_file.parent().unwrap()).unwrap();
        std::fs::write(&plan_file, PLAN).unwrap();

        assert_eq!(sync_master_rollforwards(&project).unwrap(), 0);
        let advanced = PLAN.replace("20260821T120000Z", "20260828T120000Z");
        std::fs::write(&plan_file, advanced).unwrap();

        assert_eq!(sync_master_rollforwards(&project).unwrap(), 1);
        let rendered = std::fs::read_to_string(&plan_file).unwrap();
        assert!(rendered.contains("DTSTART:20260821T120000Z"));
        assert!(rendered.contains("RECURRENCE-ID:20260821T120000Z"));
        assert!(plans_sync_store_path(&project).exists());
    }
}
