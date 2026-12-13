//! Field-wise three-way reconciliation between Actions and the plans vdir.
//!
//! The plans vdir is the complete integration boundary. No server, account,
//! href, ETag, or transport-specific metadata enters this module. Each owned
//! VTODO field is merged independently against its last-agreed value so a
//! conflict in one field never blocks safe changes in another.

use crate::domain::time::{planned_end, planned_start, with_planned_end, with_planned_start};
use chrono::{DateTime, Local, Utc};
use icalendar::{Calendar, CalendarComponent, Component, Event, EventLike, Todo, TodoStatus};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};
use uuid::Uuid;

use super::expand::{next_active_slot, render_occurrence};
use super::habit_series::{HabitSeriesEntry, HabitSeriesInput};
use super::ics::{
    ICSPlan, OccurrenceActionFields, OccurrenceOp, PlanActionProjection, action_to_vtodo,
    canonical_occurrence_key, parse_ics, plan_id_from_ics_uid, render_master_rollforward,
    render_occurrence_action, render_occurrence_deviation, scheduled_end, set_event_end,
    set_todo_end,
};
use super::sync_store::{
    CONTEXTS_FIELD, DESCRIPTION_FIELD, MASTER_DTSTART_FIELD, PRIORITY_FIELD, PlansSyncStore,
    SCHEDULED_AT_FIELD, SCHEDULED_END_FIELD, STATE_FIELD, TITLE_FIELD, UID_FIELD,
    serialize_plans_sync_store,
};
use crate::config::PlanComponentKind;
use crate::domain::{Action, ActionState, DomainModel, Plan};
use crate::reference::select_argument_reference;
use crate::reference::{ReferenceEntity, ReferenceSelection};
use crate::workspace::actions::format::require_actions_formatting;
use crate::workspace::charter::MarkdownCharter;
use crate::workspace::resource::{
    Effect, EffectBatch, ExpectedResource, ResourceLocation, ResourcePrecondition,
};
use crate::workspace::sidecar::{
    ActionMeta, ActionPlanLink, CharterMetadata, OccurrenceSnapshot, render_sidecar,
};
use crate::workspace::store::{Workspace, WorkspaceError};
use crate::workspace::templates::instantiate_template;
use crate::workspace::{OutputFormat, SourcedAction, format};

type Time = Option<DateTime<Local>>;

/// A conventional three-way merge result for one field.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Reconcile<T> {
    NoOp,
    TakeAction(T),
    TakeCalendar(T),
    Converged(T),
    Conflict { action: T, calendar: T },
}

/// Merge one field. A missing base means first sync. A missing calendar value
/// means the complete VTODO resource is absent, so ClearHead recreates its
/// projection rather than treating deletion as an instruction to erase Action
/// data. Nullable fields use `T = Option<_>`, preserving the distinction
/// between an absent resource and an explicitly absent DTSTART/DUE/DESCRIPTION.
pub fn reconcile<T: PartialEq + Clone>(
    action: &T,
    base: Option<&T>,
    calendar: Option<&T>,
) -> Reconcile<T> {
    reconcile_by(action, base, calendar, PartialEq::eq)
}

/// Some fields have more than one wire spelling for the same value.
pub(super) fn reconcile_by<T: Clone>(
    action: &T,
    base: Option<&T>,
    calendar: Option<&T>,
    same: impl Fn(&T, &T) -> bool,
) -> Reconcile<T> {
    let Some(calendar) = calendar else {
        return Reconcile::TakeAction(action.clone());
    };
    let Some(base) = base else {
        return if same(action, calendar) {
            Reconcile::Converged(action.clone())
        } else {
            Reconcile::Conflict {
                action: action.clone(),
                calendar: calendar.clone(),
            }
        };
    };

    match (!same(action, base), !same(calendar, base)) {
        (false, false) => Reconcile::NoOp,
        (true, false) => Reconcile::TakeAction(action.clone()),
        (false, true) => Reconcile::TakeCalendar(calendar.clone()),
        (true, true) if same(action, calendar) => Reconcile::Converged(action.clone()),
        (true, true) => Reconcile::Conflict {
            action: action.clone(),
            calendar: calendar.clone(),
        },
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SyncField {
    ScheduledAt,
    ScheduledEnd,
    State,
    Title,
    Description,
    Priority,
    Contexts,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyncEntry {
    pub action_id: Uuid,
    /// Original interoperable UID, which may not itself be a UUID.
    pub uid: String,
    /// Canonical original slot when this entry reconciles a materialized
    /// recurring occurrence. One-off Plan entries leave this absent.
    pub occurrence_key: Option<String>,
    pub name: String,
    pub scheduled_at: Reconcile<Time>,
    pub scheduled_end: Reconcile<Time>,
    pub state: Reconcile<ActionState>,
    pub title: Reconcile<String>,
    pub description: Reconcile<Option<String>>,
    pub priority: Reconcile<Option<u32>>,
    pub contexts: Reconcile<Option<Vec<String>>>,
    /// Auxiliary RFC 5545 completion timestamp used when calendar STATUS wins.
    pub calendar_completed_at: Time,
}

impl SyncEntry {
    pub fn outcomes(&self) -> [(SyncField, OutcomeKind); 7] {
        [
            (SyncField::ScheduledAt, kind(&self.scheduled_at)),
            (SyncField::ScheduledEnd, kind(&self.scheduled_end)),
            (SyncField::State, kind(&self.state)),
            (SyncField::Title, kind(&self.title)),
            (SyncField::Description, kind(&self.description)),
            (SyncField::Priority, kind(&self.priority)),
            (SyncField::Contexts, kind(&self.contexts)),
        ]
    }

    fn is_noop(&self) -> bool {
        self.outcomes()
            .iter()
            .all(|(_, outcome)| *outcome == OutcomeKind::NoOp)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OutcomeKind {
    NoOp,
    TakeAction,
    TakeCalendar,
    Converged,
    Conflict,
}

fn resolve_one<T: Clone>(outcome: &mut Reconcile<T>, choice: SyncConflictResolution) {
    let Reconcile::Conflict { action, calendar } = outcome else {
        return;
    };
    *outcome = match choice {
        SyncConflictResolution::PreferAction => Reconcile::TakeAction(action.clone()),
        SyncConflictResolution::PreferCalendar => Reconcile::TakeCalendar(calendar.clone()),
    };
}

pub(super) fn kind<T>(outcome: &Reconcile<T>) -> OutcomeKind {
    match outcome {
        Reconcile::NoOp => OutcomeKind::NoOp,
        Reconcile::TakeAction(_) => OutcomeKind::TakeAction,
        Reconcile::TakeCalendar(_) => OutcomeKind::TakeCalendar,
        Reconcile::Converged(_) => OutcomeKind::Converged,
        Reconcile::Conflict { .. } => OutcomeKind::Conflict,
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct SyncTally {
    /// Actions with at least one field in this outcome category.
    pub take_action: usize,
    pub take_calendar: usize,
    pub converged: usize,
    pub conflict: usize,
}

/// A calendar-created VTODO that will become a new Action in the charter
/// selected by its containing vdir directory.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyncImport {
    pub action: PlanActionProjection,
    pub plans_dir: PathBuf,
    pub charter_name: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SyncLifecycleKind {
    CalendarDeleted,
    ActionUnscheduled,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SyncLifecycleEntry {
    pub action_id: Uuid,
    pub kind: SyncLifecycleKind,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SyncReport {
    pub entries: Vec<SyncEntry>,
    pub imports: Vec<SyncImport>,
    pub lifecycle: Vec<SyncLifecycleEntry>,
    pub habit_exports: Vec<Uuid>,
    /// Recurring calendar events taken in as new Habits: id and name.
    pub habit_adoptions: Vec<(Uuid, String)>,
    pub habit_series: Vec<HabitSeriesEntry>,
    pub habit_pending: Vec<Uuid>,
    pub warnings: Vec<String>,
}

/// Which side wins a remaining field conflict.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SyncConflictResolution {
    PreferAction,
    PreferCalendar,
}

/// A person's decision on remaining conflicts: which side wins, for every
/// conflicting action or only the one `action` references.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyncConflictChoice {
    pub prefer: SyncConflictResolution,
    /// A full or short UUID, selected among the actions still in conflict.
    pub action: Option<String>,
}

impl ReferenceEntity for SyncEntry {
    fn reference_id(&self) -> Uuid {
        self.action_id
    }

    fn reference_alias(&self) -> Option<&str> {
        None
    }
}

impl SyncReport {
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
            && self.imports.is_empty()
            && self.lifecycle.is_empty()
            && self.habit_exports.is_empty()
            && self.habit_adoptions.is_empty()
            && self.habit_series.is_empty()
            && self.habit_pending.is_empty()
            && self.warnings.is_empty()
    }

    /// Apply `choice` to the conflicts it covers. A scoped choice must select
    /// exactly one action that is still in conflict; other actions keep theirs.
    pub fn resolve_conflicts(
        mut self,
        choice: Option<&SyncConflictChoice>,
    ) -> Result<Self, WorkspaceError> {
        let Some(choice) = choice else {
            return Ok(self);
        };
        let scope = match &choice.action {
            Some(query) => Some(self.conflicting_action(query)?),
            None => None,
        };
        let prefer = choice.prefer;
        for entry in &mut self.entries {
            if scope.is_some_and(|id| id != entry.action_id) {
                continue;
            }
            resolve_one(&mut entry.scheduled_at, prefer);
            resolve_one(&mut entry.scheduled_end, prefer);
            resolve_one(&mut entry.state, prefer);
            resolve_one(&mut entry.title, prefer);
            resolve_one(&mut entry.description, prefer);
            resolve_one(&mut entry.priority, prefer);
            resolve_one(&mut entry.contexts, prefer);
        }
        for entry in &mut self.habit_series {
            if scope.is_none_or(|id| id == entry.target_id()) {
                resolve_one(&mut entry.title, prefer);
                resolve_one(&mut entry.recurrence, prefer);
                resolve_one(&mut entry.description, prefer);
                resolve_one(&mut entry.block, prefer);
                resolve_one(&mut entry.exceptions, prefer);
            }
        }
        Ok(self)
    }

    /// The one still-conflicting Action or Habit `query` references.
    fn conflicting_action(&self, query: &str) -> Result<Uuid, WorkspaceError> {
        let conflicts: Vec<&dyn ReferenceEntity> = self
            .entries
            .iter()
            .filter(|entry| {
                entry
                    .outcomes()
                    .iter()
                    .any(|(_, kind)| *kind == OutcomeKind::Conflict)
            })
            .map(|entry| entry as &dyn ReferenceEntity)
            .chain(
                self.habit_series
                    .iter()
                    .filter(|entry| entry.outcomes().contains(&OutcomeKind::Conflict))
                    .map(|entry| entry as &dyn ReferenceEntity),
            )
            .collect();
        match select_argument_reference(&conflicts, query)
            .map_err(|error| WorkspaceError::Actions(error.to_string()))?
        {
            ReferenceSelection::Unique { index, .. } => Ok(conflicts[index].reference_id()),
            ReferenceSelection::NotFound => Err(WorkspaceError::Actions(format!(
                "no unresolved calendar conflict matches '{query}'"
            ))),
            ReferenceSelection::Ambiguous { indices, .. } => {
                let candidates = indices
                    .iter()
                    .map(|&index| conflicts[index].reference_id().to_string())
                    .collect::<Vec<_>>()
                    .join(", ");
                Err(WorkspaceError::Actions(format!(
                    "'{query}' matches more than one conflicting action: {candidates}"
                )))
            }
        }
    }

    pub fn tally(&self) -> SyncTally {
        let mut tally = SyncTally {
            take_action: self.habit_exports.len(),
            take_calendar: self.imports.len() + self.habit_adoptions.len(),
            ..SyncTally::default()
        };
        for lifecycle in &self.lifecycle {
            match lifecycle.kind {
                SyncLifecycleKind::CalendarDeleted => tally.take_calendar += 1,
                SyncLifecycleKind::ActionUnscheduled => tally.take_action += 1,
            }
        }
        for entry in &self.entries {
            tally.record(entry.outcomes().map(|(_, kind)| kind));
        }
        for entry in &self.habit_series {
            tally.record(entry.outcomes());
        }
        tally
    }
}

impl SyncTally {
    fn record(&mut self, outcomes: impl AsRef<[OutcomeKind]>) {
        let outcomes = outcomes.as_ref();
        let push = outcomes.contains(&OutcomeKind::TakeAction);
        let pull = outcomes.contains(&OutcomeKind::TakeCalendar);
        let conflict = outcomes.contains(&OutcomeKind::Conflict);
        self.take_action += usize::from(push);
        self.take_calendar += usize::from(pull);
        self.conflict += usize::from(conflict);
        self.converged +=
            usize::from(!push && !pull && !conflict && outcomes.contains(&OutcomeKind::Converged));
    }
}

/// Plan one-off Action/Plan reconciliation by the durable semantic relation.
///
/// Already-linked Actions join Plans by `Action.plan_id`. An unlinked scheduled
/// Action produces the initial Action-owned projection; unscheduled Actions,
/// recurring Plans, occurrence tokens, and their grafted subtrees remain local.
pub fn plan_one_off_sync(
    model: &DomainModel,
    store: &PlansSyncStore,
    plans: &[ICSPlan],
) -> Result<SyncReport, WorkspaceError> {
    let scheduled_bases: HashMap<Uuid, Time> = store.field_bases(SCHEDULED_AT_FIELD)?;
    let end_bases: HashMap<Uuid, Time> = store.field_bases(SCHEDULED_END_FIELD)?;
    let state_bases: HashMap<Uuid, ActionState> = store.field_bases(STATE_FIELD)?;
    let title_bases: HashMap<Uuid, String> = store.field_bases(TITLE_FIELD)?;
    let description_bases: HashMap<Uuid, Option<String>> = store.field_bases(DESCRIPTION_FIELD)?;
    let priority_bases: HashMap<Uuid, Option<u32>> = store.field_bases(PRIORITY_FIELD)?;
    let contexts_bases: HashMap<Uuid, Option<Vec<String>>> = store.field_bases(CONTEXTS_FIELD)?;

    let mut one_off = HashMap::new();
    for plan in plans.iter().filter(|plan| plan.plan.recurrence.is_none()) {
        if one_off.insert(plan.plan.id, plan).is_some() {
            return Err(WorkspaceError::Parse(format!(
                "one-off Plan {} appears more than once",
                plan.plan.id
            )));
        }
    }

    let mut report = SyncReport::default();
    let occurrence_owned = occurrence_subtree_ids(model);
    for action in model.all_actions() {
        if action.external_occurrence_key.is_some() || occurrence_owned.contains(&action.id) {
            continue;
        }
        let Some(plan_id) = action.plan_id else {
            if action.planned.is_none() {
                continue;
            }
            let action_contexts = normalized_contexts(action.contexts.clone());
            report.entries.push(SyncEntry {
                action_id: action.id,
                uid: action.id.to_string(),
                occurrence_key: None,
                name: action.name.clone(),
                scheduled_at: Reconcile::TakeAction(planned_start(action.planned.as_ref())),
                scheduled_end: Reconcile::TakeAction(planned_end(action.planned.as_ref())),
                state: Reconcile::TakeAction(action.state),
                title: Reconcile::TakeAction(action.name.clone()),
                description: Reconcile::TakeAction(action.description.clone()),
                priority: Reconcile::TakeAction(action.priority),
                contexts: Reconcile::TakeAction(action_contexts),
                calendar_completed_at: None,
            });
            continue;
        };
        let Some(resource) = one_off.get(&plan_id) else {
            continue;
        };
        let uid = resource
            .plan
            .external_id
            .clone()
            .unwrap_or_else(|| resource.plan.id.to_string());
        let action_contexts = normalized_contexts(action.contexts.clone());
        let (state, title, description, priority, contexts, completed_at) =
            match (resource.component_kind, resource.task_fields.as_ref()) {
                (PlanComponentKind::VTodo, Some(task)) => (
                    reconcile(
                        &action.state,
                        state_bases.get(&action.id),
                        Some(&task.state),
                    ),
                    reconcile(
                        &action.name,
                        title_bases.get(&action.id),
                        Some(&resource.plan.name),
                    ),
                    reconcile(
                        &action.description,
                        description_bases.get(&action.id),
                        Some(&resource.plan.description),
                    ),
                    reconcile(
                        &action.priority,
                        priority_bases.get(&action.id),
                        Some(&task.priority),
                    ),
                    reconcile(
                        &action_contexts,
                        contexts_bases.get(&action.id),
                        Some(&task.contexts),
                    ),
                    task.completed_at,
                ),
                // An event is a block of time with a name and a description
                // (ics_schedule_spec.md, Field authority); task fields stay local.
                _ => (
                    Reconcile::NoOp,
                    reconcile_event_text(
                        &action.name,
                        title_bases.get(&action.id),
                        &resource.plan.name,
                    ),
                    reconcile_event_text(
                        &action.description,
                        description_bases.get(&action.id),
                        &resource.plan.description,
                    ),
                    Reconcile::NoOp,
                    Reconcile::NoOp,
                    None,
                ),
            };
        let entry = SyncEntry {
            action_id: action.id,
            uid,
            occurrence_key: None,
            name: action.name.clone(),
            scheduled_at: reconcile(
                &planned_start(action.planned.as_ref()),
                scheduled_bases.get(&action.id),
                Some(&resource.plan.dtstart),
            ),
            scheduled_end: reconcile(
                &planned_end(action.planned.as_ref()),
                end_bases.get(&action.id),
                Some(&resource.schedule_end),
            ),
            state,
            title,
            description,
            priority,
            contexts,
            calendar_completed_at: completed_at,
        };
        if !entry.is_noop() {
            report.entries.push(entry);
        }
    }
    Ok(report)
}

/// A one-off event's name and description used to be the Action's alone, so an
/// event synced before they merged has no base for them. For now the Action
/// wins there instead of raising a conflict (Darrion, 2026-12-13); with a base,
/// the usual three-way merge applies.
fn reconcile_event_text<T: PartialEq + Clone>(
    action: &T,
    base: Option<&T>,
    calendar: &T,
) -> Reconcile<T> {
    if base.is_none() && action != calendar {
        return Reconcile::TakeAction(action.clone());
    }
    reconcile(action, base, Some(calendar))
}

/// Plan recurring-occurrence schedule reconciliation by the durable token link.
///
/// The token's Action UUID locates its materialized line while `(Plan id,
/// canonical slot)` from its sidecar link locates the immutable recurrence
/// address. The rendered override supplies the calendar side of the merge; a
/// move never changes either identity.
pub fn plan_recurring_occurrence_sync(
    model: &DomainModel,
    store: &PlansSyncStore,
    plans: &[ICSPlan],
) -> Result<SyncReport, WorkspaceError> {
    let scheduled_bases: HashMap<Uuid, Time> = store.field_bases(SCHEDULED_AT_FIELD)?;
    let end_bases: HashMap<Uuid, Time> = store.field_bases(SCHEDULED_END_FIELD)?;
    let state_bases: HashMap<Uuid, ActionState> = store.field_bases(STATE_FIELD)?;
    let title_bases: HashMap<Uuid, String> = store.field_bases(TITLE_FIELD)?;
    let description_bases: HashMap<Uuid, Option<String>> = store.field_bases(DESCRIPTION_FIELD)?;
    let priority_bases: HashMap<Uuid, Option<u32>> = store.field_bases(PRIORITY_FIELD)?;
    let contexts_bases: HashMap<Uuid, Option<Vec<String>>> = store.field_bases(CONTEXTS_FIELD)?;
    let actions = model
        .all_actions()
        .into_iter()
        .map(|action| (action.id, action))
        .collect::<HashMap<_, _>>();
    let mut recurring = HashMap::new();
    for plan in plans.iter().filter(|plan| plan.plan.recurrence.is_some()) {
        if recurring.insert(plan.plan.id, plan).is_some() {
            return Err(WorkspaceError::Parse(format!(
                "recurring Plan {} appears more than once",
                plan.plan.id
            )));
        }
    }

    let mut report = SyncReport::default();
    for (occurrence_id, (plan_id, slot_key)) in occurrence_links(actions.values().copied()) {
        let Some(action) = actions.get(&occurrence_id) else {
            continue;
        };
        let Some(plan) = recurring.get(&plan_id) else {
            continue;
        };
        let uid = plan
            .plan
            .external_id
            .clone()
            .unwrap_or_else(|| plan.plan.id.to_string());
        let slot = parse_occurrence_key(&slot_key).ok_or_else(|| {
            WorkspaceError::Parse(format!(
                "materialized occurrence {occurrence_id} has invalid canonical slot {slot_key}"
            ))
        })?;
        let calendar = render_occurrence(plan, &uid, slot);
        // Stores written before occurrence schedule reconciliation did not stamp
        // a base. The canonical original slot is a safe scheduled-at baseline:
        // it distinguishes a peer move from an Action move without guessing by
        // timestamps. New stamps persist both schedule bases explicitly.
        let fallback_scheduled_base = Some(slot);
        let scheduled_base = scheduled_bases
            .get(&occurrence_id)
            .or(Some(&fallback_scheduled_base));
        let action_contexts = normalized_contexts(action.contexts.clone());
        let (state, title, description, priority, contexts, completed_at) =
            if plan.component_kind == PlanComponentKind::VTodo {
                (
                    reconcile(
                        &action.state,
                        state_bases.get(&occurrence_id),
                        Some(&calendar.state),
                    ),
                    reconcile(
                        &action.name,
                        title_bases.get(&occurrence_id),
                        Some(&calendar.name),
                    ),
                    reconcile(
                        &action.description,
                        description_bases.get(&occurrence_id),
                        Some(&calendar.description),
                    ),
                    reconcile(
                        &action.priority,
                        priority_bases.get(&occurrence_id),
                        Some(&calendar.priority),
                    ),
                    reconcile(
                        &action_contexts,
                        contexts_bases.get(&occurrence_id),
                        Some(&normalized_contexts(calendar.contexts.clone())),
                    ),
                    calendar.completed_at.map(|completed| completed.at()),
                )
            } else {
                (
                    Reconcile::NoOp,
                    Reconcile::NoOp,
                    Reconcile::NoOp,
                    Reconcile::NoOp,
                    Reconcile::NoOp,
                    None,
                )
            };
        let entry = SyncEntry {
            action_id: occurrence_id,
            uid,
            occurrence_key: Some(slot_key),
            name: action.name.clone(),
            scheduled_at: reconcile(
                &planned_start(action.planned.as_ref()),
                scheduled_base,
                Some(&planned_start(calendar.planned.as_ref())),
            ),
            scheduled_end: reconcile(
                &planned_end(action.planned.as_ref()),
                end_bases.get(&occurrence_id),
                Some(&planned_end(calendar.planned.as_ref())),
            ),
            state,
            title,
            description,
            priority,
            contexts,
            calendar_completed_at: completed_at,
        };
        if !entry.is_noop() {
            report.entries.push(entry);
        }
    }
    Ok(report)
}

/// The ids of every materialized occurrence token **and its grafted subtree**.
///
/// A token root is any action carrying an occurrence link (see
/// [`occurrence_links`]); its grafted
/// template steps are its descendants by `parent_id`. Together they are the actions
/// the plans vdir represents through the master (RRULE occurrence + completion
/// deviations) or keeps purely local — so one-off reconciliation excludes them
/// from standalone creation. Returns an empty set when no tokens are stamped, the
/// non-recurring common case.
fn occurrence_subtree_ids(model: &DomainModel) -> HashSet<Uuid> {
    let actions = model.all_actions();
    let roots: HashSet<_> = occurrence_links(actions.iter().copied())
        .into_keys()
        .chain(
            actions
                .iter()
                .filter(|action| action.native_occurrence.is_some())
                .map(|action| action.id),
        )
        .collect();
    if roots.is_empty() {
        return HashSet::new();
    }
    let parent_of: HashMap<Uuid, Option<Uuid>> =
        actions.iter().map(|a| (a.id, a.parent_id)).collect();

    let mut owned = HashSet::new();
    for action in &actions {
        // Walk the parent chain; if it reaches a token root the action is part of
        // that occurrence's subtree. The chain is a finite tree, so this terminates.
        let mut cursor = Some(action.id);
        while let Some(id) = cursor {
            if roots.contains(&id) {
                owned.insert(action.id);
                break;
            }
            cursor = parent_of.get(&id).copied().flatten();
        }
    }
    owned
}

/// Materialized recurring occurrences among `actions`, as `occurrence id ->
/// (Plan id, canonical slot key)`.
///
/// The link is durable sidecar metadata hydrated onto the Action, so an
/// occurrence stays linked until resolution replaces the link with its frozen
/// [`OccurrenceSnapshot`].
pub fn occurrence_links<'a>(
    actions: impl IntoIterator<Item = &'a Action>,
) -> HashMap<Uuid, (Uuid, String)> {
    actions
        .into_iter()
        .filter_map(|action| {
            let slot = action.external_occurrence_key.clone()?;
            Some((action.id, (action.plan_id?, slot)))
        })
        .collect()
}

fn normalized_contexts(mut contexts: Option<Vec<String>>) -> Option<Vec<String>> {
    if let Some(values) = &mut contexts {
        values.retain(|value| !value.is_empty());
        values.sort();
        values.dedup();
        if values.is_empty() {
            return None;
        }
    }
    contexts
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct AppliedSync {
    pub take_action: usize,
    pub take_calendar: usize,
    pub converged: usize,
    pub conflict: usize,
}

#[derive(Debug, Clone)]
struct PendingActionMirror {
    action_id: Uuid,
    uid: String,
    occurrence_key: Option<String>,
    action: Action,
    fields: Vec<SyncField>,
}

#[derive(Debug)]
struct AppliedReport {
    dirty_actions: HashSet<PathBuf>,
    mirrors: Vec<PendingActionMirror>,
}

fn apply_report(
    workspace: &mut Workspace,
    store: &mut PlansSyncStore,
    report: &SyncReport,
) -> Result<AppliedReport, WorkspaceError> {
    let mut dirty_actions = HashSet::new();
    let mut mirrors = Vec::new();
    let mut applied = AppliedSync::default();

    for import in &report.imports {
        let charter_idx = locate_import_charter(&workspace.charters, import)?;
        let actions_relative = import_actions_file(&mut workspace.charters[charter_idx], import);
        let action = action_from_projection(&import.action);
        workspace.charters[charter_idx].actions.push(SourcedAction {
            action,
            source_metadata: None,
        });
        dirty_actions.insert(actions_relative);
        stamp_projection(store, &import.action)?;
        applied.take_calendar += 1;
    }

    for entry in &report.entries {
        let Some((charter_idx, action_idx)) = locate_action(&workspace.charters, entry.action_id)
        else {
            return Err(WorkspaceError::Parse(format!(
                "sync action not found in workspace: {}",
                entry.action_id
            )));
        };
        store.stamp(entry.action_id, UID_FIELD, &entry.uid)?;
        let actions_relative = workspace.charters[charter_idx]
            .actions_file
            .clone()
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "sync charter for action {} has no actions_file",
                    entry.action_id
                ))
            })?;

        let (push_fields, action_for_calendar) = {
            let mut push_fields = Vec::new();
            let action = &mut workspace.charters[charter_idx].actions[action_idx].action;
            // Both ends are reconciled as absolute instants, then set together,
            // so a start the calendar moved never drags an end it left alone.
            let mut scheduled_at = planned_start(action.planned.as_ref());
            let mut end_at = planned_end(action.planned.as_ref());
            apply_time_outcome(
                &entry.scheduled_at,
                &mut scheduled_at,
                entry.action_id,
                SCHEDULED_AT_FIELD,
                SyncField::ScheduledAt,
                &mut push_fields,
                store,
                &mut applied,
            )?;
            apply_time_outcome(
                &entry.scheduled_end,
                &mut end_at,
                entry.action_id,
                SCHEDULED_END_FIELD,
                SyncField::ScheduledEnd,
                &mut push_fields,
                store,
                &mut applied,
            )?;
            action.planned =
                with_planned_end(with_planned_start(action.planned, scheduled_at), end_at);
            apply_state_outcome(
                &entry.state,
                entry.calendar_completed_at,
                action,
                entry.action_id,
                &mut push_fields,
                store,
                &mut applied,
            )?;
            apply_value_outcome(
                &entry.title,
                &mut action.name,
                entry.action_id,
                TITLE_FIELD,
                SyncField::Title,
                &mut push_fields,
                store,
                &mut applied,
            )?;
            apply_value_outcome(
                &entry.description,
                &mut action.description,
                entry.action_id,
                DESCRIPTION_FIELD,
                SyncField::Description,
                &mut push_fields,
                store,
                &mut applied,
            )?;
            apply_value_outcome(
                &entry.priority,
                &mut action.priority,
                entry.action_id,
                PRIORITY_FIELD,
                SyncField::Priority,
                &mut push_fields,
                store,
                &mut applied,
            )?;
            apply_value_outcome(
                &entry.contexts,
                &mut action.contexts,
                entry.action_id,
                CONTEXTS_FIELD,
                SyncField::Contexts,
                &mut push_fields,
                store,
                &mut applied,
            )?;
            (push_fields, action.clone())
        };

        if entry
            .outcomes()
            .iter()
            .any(|(_, outcome)| *outcome == OutcomeKind::TakeCalendar)
        {
            dirty_actions.insert(actions_relative);
        }
        if !push_fields.is_empty() {
            mirrors.push(PendingActionMirror {
                action_id: entry.action_id,
                uid: entry.uid.clone(),
                occurrence_key: entry.occurrence_key.clone(),
                action: action_for_calendar,
                fields: push_fields,
            });
        }
    }

    Ok(AppliedReport {
        dirty_actions,
        mirrors,
    })
}

/// Immutable Action-file evidence supplied by a host for sync preparation.
#[derive(Clone, Debug)]
pub struct SyncActionResourceState {
    pub actions_file: PathBuf,
    pub location: ResourceLocation,
    pub expected: ExpectedResource,
    pub sidecar_location: ResourceLocation,
    pub sidecar_expected: ExpectedResource,
    pub sidecar: CharterMetadata,
}

/// Immutable calendar-mirror evidence supplied by a host for sync preparation.
#[derive(Clone, Debug)]
pub struct SyncMirrorResourceState {
    pub action_id: Uuid,
    pub location: ResourceLocation,
    pub expected: ExpectedResource,
    pub source: Option<String>,
    /// Observed profile for an existing linked Plan. New legacy resources use
    /// VTODO until creation moves to the Plan-oriented lifecycle.
    pub component_kind: PlanComponentKind,
}

/// One pure calendar-resource rewrite prepared before field reconciliation.
#[derive(Clone, Debug)]
pub struct SyncCalendarWrite {
    pub location: ResourceLocation,
    pub content: String,
}

/// One configured-codec conversion applied after field reconciliation so a
/// VTODO's richer peer edits are not discarded before they reach the Action.
#[derive(Clone, Debug)]
pub struct SyncCodecMigration {
    pub location: ResourceLocation,
    pub source: String,
    pub plan: Plan,
    pub component_kind: PlanComponentKind,
}

/// Parsed template steps and host-supplied identities for one possible Plan token.
#[derive(Clone, Debug)]
pub struct SyncPlanTemplate {
    pub plan_id: Uuid,
    pub steps: Vec<Action>,
    pub generated_ids: Vec<Uuid>,
}

/// Immutable host evidence and explicit nondeterministic inputs for sync preparation.
pub struct SyncPlanLink {
    pub action_id: Uuid,
    pub uid: String,
}

/// One one-off Plan relationship to remove in the same transaction as its
/// Action, sidecar, and projection-store updates.
pub struct SyncPlanUnlink {
    pub action_id: Uuid,
    /// Present when an Action-authored unschedule must also remove the observed
    /// calendar resource. Calendar-authored deletion has no remaining resource.
    pub calendar_location: Option<ResourceLocation>,
}

pub struct CalendarSyncPreparationInput {
    pub workspace: Workspace,
    pub store: PlansSyncStore,
    pub action_resources: Vec<SyncActionResourceState>,
    pub plan_links: Vec<SyncPlanLink>,
    pub plan_unlinks: Vec<SyncPlanUnlink>,
    pub mirror_resources: Vec<SyncMirrorResourceState>,
    pub calendar_writes: Vec<SyncCalendarWrite>,
    pub habit_writes: Vec<SyncCalendarWrite>,
    pub habit_series: HabitSeriesInput,
    pub codec_migrations: Vec<SyncCodecMigration>,
    pub templates: Vec<SyncPlanTemplate>,
    pub observed_resources: Vec<ResourcePrecondition>,
    pub now: DateTime<Local>,
    pub store_location: ResourceLocation,
    pub store_expected: ExpectedResource,
}

/// Optional completed-occurrence metadata evidence for lineage crystallization.
pub struct MaterializedOccurrenceArchiveState {
    pub action: Action,
    pub metadata: CharterMetadata,
    pub sidecar_location: ResourceLocation,
    pub sidecar_expected: ExpectedResource,
}

/// Immutable evidence and explicit inputs for resolving one materialized token.
pub struct MaterializedOccurrencePreparationInput {
    pub workspace: Workspace,
    pub store: PlansSyncStore,
    pub occurrence_id: Uuid,
    pub operation: OccurrenceOp,
    pub now: DateTime<Local>,
    pub plan_resources: Vec<PlanResourceState>,
    pub action_resources: Vec<SyncActionResourceState>,
    pub templates: Vec<SyncPlanTemplate>,
    pub archive: Option<MaterializedOccurrenceArchiveState>,
    pub observed_resources: Vec<ResourcePrecondition>,
    pub store_location: ResourceLocation,
    pub store_expected: ExpectedResource,
}

/// Apply a resolved sync report to immutable host evidence and prepare one effect batch.
///
/// The host owns inventory, reads, stale validation, and delivery. Core owns
/// field reconciliation, Action/calendar rendering, and merge-base updates.
pub fn prepare_sync(
    input: CalendarSyncPreparationInput,
    report: &SyncReport,
) -> Result<(EffectBatch, AppliedSync), WorkspaceError> {
    require_actions_formatting().map_err(WorkspaceError::Actions)?;
    let CalendarSyncPreparationInput {
        mut workspace,
        mut store,
        mut action_resources,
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
    } = input;
    let mut changes = apply_report(&mut workspace, &mut store, report)?;
    let mut dirty_sidecars = HashSet::new();
    let mut resolved_occurrences = Vec::new();
    // A terminal VTODO occurrence edit — whether pulled from the peer or pushed
    // from a raw Action edit — crosses the same crystallization boundary as the
    // explicit completion command. Snapshot lineage onto the active sidecar so
    // normal archival carries it forward, clear the live link, then let the
    // single-token stamper advance from the completed deviation.
    for entry in report
        .entries
        .iter()
        .filter(|entry| entry.occurrence_key.is_some())
    {
        if matches!(entry.state, Reconcile::NoOp | Reconcile::Conflict { .. }) {
            continue;
        }
        let Some((charter_idx, action_idx)) = locate_action(&workspace.charters, entry.action_id)
        else {
            continue;
        };
        let action = &workspace.charters[charter_idx].actions[action_idx].action;
        if !is_resolved(action.state) {
            continue;
        }
        let (Some(plan_id), Some(slot_key)) =
            (action.plan_id, action.external_occurrence_key.clone())
        else {
            continue;
        };
        let Some(plan) = workspace
            .charters
            .iter()
            .find_map(|charter| charter.plans.iter().find(|plan| plan.plan.id == plan_id))
        else {
            return Err(WorkspaceError::Parse(format!(
                "terminal occurrence {} has no recurring Plan {plan_id}",
                entry.action_id
            )));
        };
        let actions_file = workspace.charters[charter_idx]
            .actions_file
            .clone()
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "terminal occurrence {} has no actions file",
                    entry.action_id
                ))
            })?;
        let resource = action_resources
            .iter_mut()
            .find(|resource| resource.actions_file == actions_file)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "terminal occurrence sidecar evidence is missing for {}",
                    actions_file.display()
                ))
            })?;
        freeze_occurrence_link(
            resource
                .sidecar
                .actions
                .entry(entry.action_id.to_string())
                .or_default(),
            occurrence_snapshot(plan, &slot_key, planned_start(action.planned.as_ref())),
        );
        dirty_sidecars.insert(actions_file);
        resolved_occurrences.push((
            charter_idx,
            plan.clone(),
            parse_occurrence_key(&slot_key).ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "terminal occurrence {} has invalid canonical slot {slot_key}",
                    entry.action_id
                ))
            })?,
        ));
    }
    for (charter_idx, plan, floor) in resolved_occurrences {
        if let Some(actions_file) = stage_prepared_plan_token(
            &mut workspace.charters[charter_idx],
            &mut store,
            &plan,
            Some(floor),
            &templates,
            now,
        )? {
            changes.dirty_actions.insert(actions_file);
        }
    }
    ensure_active_occurrences_prepared(
        &mut workspace.charters,
        &mut store,
        &mut changes.dirty_actions,
        &templates,
        now,
    )?;
    let mut effects = Vec::new();
    let unlink_ids = plan_unlinks
        .iter()
        .map(|unlink| unlink.action_id)
        .collect::<HashSet<_>>();
    changes
        .mirrors
        .retain(|mirror| !unlink_ids.contains(&mirror.action_id));
    for unlink in &plan_unlinks {
        let (charter_idx, action_idx) = locate_action(&workspace.charters, unlink.action_id)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "Plan unlink Action not found in workspace: {}",
                    unlink.action_id
                ))
            })?;
        let action = &mut workspace.charters[charter_idx].actions[action_idx].action;
        action.planned = None;
        action.plan_id = None;
        let actions_file = workspace.charters[charter_idx]
            .actions_file
            .as_ref()
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "Plan unlink Action {} has no actions file",
                    unlink.action_id
                ))
            })?;
        changes.dirty_actions.insert(actions_file.clone());
        let resource = action_resources
            .iter_mut()
            .find(|resource| &resource.actions_file == actions_file)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "Plan unlink sidecar evidence is missing for {}",
                    actions_file.display()
                ))
            })?;
        if let Some(metadata) = resource
            .sidecar
            .actions
            .get_mut(&unlink.action_id.to_string())
        {
            metadata.plan = None;
            if metadata.created.is_none() && metadata.occurrence.is_none() {
                resource
                    .sidecar
                    .actions
                    .remove(&unlink.action_id.to_string());
            }
        }
        dirty_sidecars.insert(resource.actions_file.clone());
        store.clear_action_bases(unlink.action_id);
    }
    for link in plan_links {
        let (charter_idx, action_idx) = locate_action(&workspace.charters, link.action_id)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "Plan link Action not found in workspace: {}",
                    link.action_id
                ))
            })?;
        workspace.charters[charter_idx].actions[action_idx]
            .action
            .plan_id = Some(plan_id_from_ics_uid(&link.uid));
        let actions_file = workspace.charters[charter_idx]
            .actions_file
            .as_ref()
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "Plan link Action {} has no actions file",
                    link.action_id
                ))
            })?;
        let resource = action_resources
            .iter_mut()
            .find(|resource| &resource.actions_file == actions_file)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "Plan link sidecar evidence is missing for {}",
                    actions_file.display()
                ))
            })?;
        resource
            .sidecar
            .actions
            .entry(link.action_id.to_string())
            .or_default()
            .plan = Some(ActionPlanLink {
            uid: link.uid,
            occurrence_key: None,
            extra: Default::default(),
        });
        dirty_sidecars.insert(resource.actions_file.clone());
    }
    let mut expected_by_location = BTreeMap::new();
    for (location, expected) in action_resources
        .iter()
        .flat_map(|resource| {
            [
                (&resource.location, &resource.expected),
                (&resource.sidecar_location, &resource.sidecar_expected),
            ]
        })
        .chain(
            mirror_resources
                .iter()
                .map(|resource| (&resource.location, &resource.expected)),
        )
        .chain(
            observed_resources
                .iter()
                .map(|resource| (&resource.path, &resource.expected)),
        )
        .chain(std::iter::once((&store_location, &store_expected)))
    {
        if let Some(previous) = expected_by_location.insert(location.clone(), expected.clone())
            && previous != *expected
        {
            return Err(WorkspaceError::Parse(format!(
                "sync resource has inconsistent revision evidence: {location}"
            )));
        }
    }
    let preconditions = expected_by_location
        .into_iter()
        .map(|(path, expected)| ResourcePrecondition { path, expected })
        .collect::<Vec<_>>();

    let mut dirty_actions = changes.dirty_actions.into_iter().collect::<Vec<_>>();
    dirty_actions.sort();
    for actions_file in dirty_actions {
        let resource = action_resources
            .iter_mut()
            .find(|resource| resource.actions_file == actions_file)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "sync Action resource evidence is missing: {}",
                    actions_file.display()
                ))
            })?;
        let charter = workspace
            .charters
            .iter()
            .find(|charter| charter.actions_file.as_deref() == Some(actions_file.as_path()))
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "dirty Action file has no owning charter: {}",
                    actions_file.display()
                ))
            })?;
        if link_staged_occurrences(charter, &mut resource.sidecar) {
            dirty_sidecars.insert(actions_file.clone());
        }
        effects.push(Effect::Write {
            path: resource.location.clone(),
            bytes: render_actions(&charter.actions)?.into_bytes(),
        });
    }

    dirty_sidecars.extend(habit_series.apply_sidecars(
        &report.habit_series,
        &workspace,
        &mut action_resources,
    )?);
    for actions_file in dirty_sidecars {
        let resource = action_resources
            .iter()
            .find(|resource| resource.actions_file == actions_file)
            .expect("dirty sidecar has resource evidence");
        effects.push(Effect::Write {
            path: resource.sidecar_location.clone(),
            bytes: render_sidecar(&resource.sidecar)?.into_bytes(),
        });
    }

    let mut rendered_mirrors = calendar_writes
        .into_iter()
        .map(|write| (write.location, write.content))
        .collect::<BTreeMap<ResourceLocation, String>>();
    for mirror in changes.mirrors {
        let resource = mirror_resources
            .iter()
            .find(|resource| resource.action_id == mirror.action_id)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "sync calendar resource evidence is missing for Action {}",
                    mirror.action_id
                ))
            })?;
        let source = rendered_mirrors
            .get(&resource.location)
            .map(String::as_str)
            .or(resource.source.as_deref());
        let rendered = if let Some(occurrence_key) = &mirror.occurrence_key {
            render_occurrence_action(
                source.ok_or_else(|| {
                    WorkspaceError::Parse(format!(
                        "recurring occurrence {} has no master resource",
                        mirror.action_id
                    ))
                })?,
                &mirror.uid,
                occurrence_key,
                &mirror.action,
                resource.component_kind,
                OccurrenceActionFields {
                    scheduled_at: mirror.fields.contains(&SyncField::ScheduledAt),
                    scheduled_end: mirror.fields.contains(&SyncField::ScheduledEnd),
                    state: mirror.fields.contains(&SyncField::State),
                    title: mirror.fields.contains(&SyncField::Title),
                    description: mirror.fields.contains(&SyncField::Description),
                    priority: mirror.fields.contains(&SyncField::Priority),
                    contexts: mirror.fields.contains(&SyncField::Contexts),
                },
            )?
        } else {
            render_action_mirror(
                source,
                &mirror.uid,
                &mirror.action,
                &mirror.fields,
                resource.component_kind,
            )?
        };
        rendered_mirrors.insert(resource.location.clone(), rendered);
    }
    for migration in codec_migrations {
        let source = rendered_mirrors
            .get(&migration.location)
            .map(String::as_str)
            .unwrap_or(&migration.source);
        let reconciled_plan = parse_ics(source, Path::new(migration.location.path.as_str()))?
            .into_iter()
            .find(|plan| plan.plan.id == migration.plan.id)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "codec migration Plan {} disappeared during reconciliation",
                    migration.plan.id
                ))
            })?;
        let mut rendered = super::ics::render_plan_resource_with_component(
            Some(source),
            &reconciled_plan.plan,
            migration.component_kind,
        )?;
        // VEVENT -> VTODO introduces the richer profile. Seed it from the
        // reconciled native Action in this same transaction so the next sync
        // cannot mistake codec defaults for peer edits.
        if migration.component_kind == PlanComponentKind::VTodo {
            let uid = migration
                .plan
                .external_id
                .clone()
                .unwrap_or_else(|| migration.plan.id.to_string());
            if migration.plan.recurrence.is_none() {
                if let Some((charter_idx, action_idx)) = workspace
                    .charters
                    .iter()
                    .enumerate()
                    .find_map(|(charter_idx, charter)| {
                        charter
                            .actions
                            .iter()
                            .position(|action| action.action.plan_id == Some(migration.plan.id))
                            .map(|action_idx| (charter_idx, action_idx))
                    })
                {
                    rendered = render_action_mirror(
                        Some(&rendered),
                        &uid,
                        &workspace.charters[charter_idx].actions[action_idx].action,
                        &[
                            SyncField::ScheduledAt,
                            SyncField::ScheduledEnd,
                            SyncField::State,
                            SyncField::Title,
                            SyncField::Description,
                            SyncField::Priority,
                            SyncField::Contexts,
                        ],
                        PlanComponentKind::VTodo,
                    )?;
                }
            } else {
                let links = occurrence_links(
                    workspace
                        .charters
                        .iter()
                        .flat_map(|charter| charter.actions.iter().map(|sourced| &sourced.action)),
                );
                for (occurrence_id, (plan_id, slot_key)) in links {
                    if plan_id != migration.plan.id {
                        continue;
                    }
                    if let Some((charter_idx, action_idx)) =
                        locate_action(&workspace.charters, occurrence_id)
                    {
                        rendered = render_occurrence_action(
                            &rendered,
                            &uid,
                            &slot_key,
                            &workspace.charters[charter_idx].actions[action_idx].action,
                            PlanComponentKind::VTodo,
                            OccurrenceActionFields::all(),
                        )?;
                    }
                }
            }
        }
        rendered_mirrors.insert(migration.location, rendered);
    }
    effects.extend(
        rendered_mirrors
            .into_iter()
            .map(|(path, content)| Effect::Write {
                path,
                bytes: content.into_bytes(),
            }),
    );
    habit_series.prepare(&report.habit_series, &mut store, &mut effects)?;
    effects.extend(habit_writes.into_iter().map(|write| Effect::Write {
        path: write.location,
        bytes: write.content.into_bytes(),
    }));
    effects.extend(
        plan_unlinks
            .into_iter()
            .filter_map(|unlink| unlink.calendar_location.map(|path| Effect::Remove { path })),
    );

    effects.push(Effect::Write {
        path: store_location,
        bytes: serialize_plans_sync_store(&store)?.into_bytes(),
    });
    let batch = EffectBatch::new(effects, preconditions)
        .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    let tally = report.tally();
    Ok((
        batch,
        AppliedSync {
            take_action: tally.take_action,
            take_calendar: tally.take_calendar,
            converged: tally.converged,
            conflict: tally.conflict,
        },
    ))
}

/// Resolve a materialized recurring token without touching a host.
pub fn prepare_materialized_occurrence_resolution(
    input: MaterializedOccurrencePreparationInput,
) -> Result<(EffectBatch, bool), WorkspaceError> {
    require_actions_formatting().map_err(WorkspaceError::Actions)?;
    let mut input = input;
    fold_materialized_occurrence_resolution(&mut input)
}

/// Fold resolution into an already-loaded transaction snapshot.
pub fn fold_materialized_occurrence_resolution(
    input: &mut MaterializedOccurrencePreparationInput,
) -> Result<(EffectBatch, bool), WorkspaceError> {
    let MaterializedOccurrencePreparationInput {
        workspace,
        store,
        occurrence_id,
        operation,
        now,
        plan_resources,
        action_resources,
        templates,
        archive,
        observed_resources,
        store_location,
        store_expected,
    } = input;
    let occurrence_id = *occurrence_id;
    let now = *now;
    // Closing keeps the line in place; find its Plan link in the sidecar of
    // whichever resource holds the occurrence.
    let occurrence_key = occurrence_id.to_string();
    let linked = action_resources
        .iter()
        .enumerate()
        .find_map(|(index, resource)| {
            let link = resource
                .sidecar
                .actions
                .get(&occurrence_key)?
                .plan
                .as_ref()?;
            Some((
                index,
                plan_id_from_ics_uid(&link.uid),
                link.occurrence_key.clone()?,
            ))
        });
    let Some((live_sidecar, plan_id, slot_key)) = linked else {
        let batch = EffectBatch::new(Vec::new(), observed_resources.clone())
            .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
        return Ok((batch, false));
    };

    let mut matched = None;
    for resource in plan_resources.iter() {
        for plan in parse_ics(&resource.source, Path::new(resource.location.path.as_str()))? {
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
    let Some((plan_resource, plan)) = matched else {
        return Err(WorkspaceError::Parse(format!(
            "recurring plan {plan_id} not found in the plans vdir"
        )));
    };
    // A legacy UUIDv5 copy can carry an occurrence link to a one-off resource.
    // It is not a series token: leave its metadata and calendar bytes untouched.
    if plan.plan.recurrence.is_none() {
        let batch = EffectBatch::new(Vec::new(), observed_resources.clone())
            .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
        return Ok((batch, false));
    }
    let uid = plan.plan.external_id.as_deref().ok_or_else(|| {
        WorkspaceError::Parse(format!("recurring plan {plan_id} has no UID to key on"))
    })?;
    let rendered_plan =
        render_occurrence_deviation(&plan_resource.source, uid, &slot_key, operation)?;

    if let Some(archive) = archive.as_mut() {
        let entry = archive
            .metadata
            .actions
            .entry(occurrence_id.to_string())
            .or_insert_with(ActionMeta::default);
        freeze_occurrence_link(
            entry,
            occurrence_snapshot(
                &plan,
                &slot_key,
                planned_start(archive.action.planned.as_ref()),
            ),
        );
    }
    let live = &mut action_resources[live_sidecar];
    if let Some(meta) = live.sidecar.actions.get_mut(&occurrence_key) {
        if archive.is_none() {
            let action = workspace
                .charters
                .iter()
                .flat_map(|c| &c.actions)
                .find(|a| a.action.id == occurrence_id);
            freeze_occurrence_link(
                meta,
                occurrence_snapshot(
                    &plan,
                    &slot_key,
                    action.and_then(|a| planned_start(a.action.planned.as_ref())),
                ),
            );
        }
        meta.plan = None;
        if meta.created.is_none() && meta.occurrence.is_none() {
            live.sidecar.actions.remove(&occurrence_key);
        }
    }
    let mut dirty_sidecars = HashSet::from([live.actions_file.clone()]);
    // An occurrence resolved before it was closed is still a live line; drop its
    // hydrated link too, so staging below does not relink it.
    if let Some((charter_idx, action_idx)) = locate_action(&workspace.charters, occurrence_id) {
        let action = &mut workspace.charters[charter_idx].actions[action_idx].action;
        action.plan_id = None;
        action.external_occurrence_key = None;
    }

    let mut dirty_actions = HashSet::new();
    let floor = parse_occurrence_key(&slot_key);
    if let Some(charter_idx) = workspace
        .charters
        .iter()
        .position(|charter| charter.plans.iter().any(|value| value.plan.id == plan_id))
        && let Some(workspace_plan) = workspace.charters[charter_idx]
            .plans
            .iter()
            .find(|value| value.plan.id == plan_id)
            .cloned()
        && let Some(actions_file) = stage_prepared_plan_token(
            &mut workspace.charters[charter_idx],
            store,
            &workspace_plan,
            floor,
            templates,
            now,
        )?
    {
        dirty_actions.insert(actions_file);
    }

    let mut effects = vec![Effect::Write {
        path: plan_resource.location.clone(),
        bytes: rendered_plan.clone().into_bytes(),
    }];
    for actions_file in dirty_actions {
        let resource = action_resources
            .iter_mut()
            .find(|resource| resource.actions_file == actions_file)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "occurrence Action resource evidence is missing: {}",
                    actions_file.display()
                ))
            })?;
        let charter = workspace
            .charters
            .iter()
            .find(|charter| charter.actions_file.as_deref() == Some(actions_file.as_path()))
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "occurrence Action file has no owning charter: {}",
                    actions_file.display()
                ))
            })?;
        if link_staged_occurrences(charter, &mut resource.sidecar) {
            dirty_sidecars.insert(actions_file.clone());
        }
        effects.push(Effect::Write {
            path: resource.location.clone(),
            bytes: render_actions(&charter.actions)?.into_bytes(),
        });
    }
    for resource in action_resources
        .iter()
        .filter(|resource| dirty_sidecars.contains(&resource.actions_file))
    {
        effects.push(Effect::Write {
            path: resource.sidecar_location.clone(),
            bytes: render_sidecar(&resource.sidecar)?.into_bytes(),
        });
    }
    if let Some(archive) = archive.as_ref() {
        effects.push(Effect::Write {
            path: archive.sidecar_location.clone(),
            bytes: render_sidecar(&archive.metadata)?.into_bytes(),
        });
    }
    effects.push(Effect::Write {
        path: store_location.clone(),
        bytes: serialize_plans_sync_store(store)?.into_bytes(),
    });

    let mut expected_by_location = BTreeMap::new();
    for precondition in observed_resources
        .clone()
        .into_iter()
        .chain(
            action_resources
                .iter()
                .map(|resource| ResourcePrecondition {
                    path: resource.location.clone(),
                    expected: resource.expected.clone(),
                }),
        )
        .chain(
            action_resources
                .iter()
                .filter(|resource| dirty_sidecars.contains(&resource.actions_file))
                .map(|resource| ResourcePrecondition {
                    path: resource.sidecar_location.clone(),
                    expected: resource.sidecar_expected.clone(),
                }),
        )
        .chain(archive.iter().map(|archive| ResourcePrecondition {
            path: archive.sidecar_location.clone(),
            expected: archive.sidecar_expected.clone(),
        }))
        .chain(std::iter::once(ResourcePrecondition {
            path: store_location.clone(),
            expected: store_expected.clone(),
        }))
    {
        if let Some(previous) =
            expected_by_location.insert(precondition.path.clone(), precondition.expected.clone())
            && previous != precondition.expected
        {
            return Err(WorkspaceError::Parse(format!(
                "occurrence resource has inconsistent revision evidence: {}",
                precondition.path
            )));
        }
    }
    let location = plan_resource.location.clone();
    plan_resources
        .iter_mut()
        .find(|r| r.location == location)
        .unwrap()
        .source = rendered_plan;
    let batch = EffectBatch::new(
        effects,
        expected_by_location
            .into_iter()
            .map(|(path, expected)| ResourcePrecondition { path, expected })
            .collect(),
    )
    .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    Ok((batch, true))
}

/// Frozen lineage for one resolved occurrence of `plan`.
fn occurrence_snapshot(
    plan: &super::ics::ICSPlan,
    slot_key: &str,
    scheduled_at: Option<DateTime<Local>>,
) -> OccurrenceSnapshot {
    OccurrenceSnapshot {
        plan_id: plan.plan.id,
        plan_uid: plan.plan.external_id.clone(),
        occurrence_key: slot_key.to_string(),
        plan_title: plan.plan.name.clone(),
        scheduled_at,
        rrule: plan.plan.recurrence.as_ref().map(|recurrence| {
            let text = recurrence.to_string();
            text.strip_prefix("R:").unwrap_or(&text).to_string()
        }),
        template: plan.plan.template_name.clone(),
        extra: Default::default(),
    }
}

/// Replace a resolved occurrence's live Plan link with its frozen snapshot, so
/// the sidecar holds exactly one form of the link. An existing snapshot wins.
fn freeze_occurrence_link(meta: &mut ActionMeta, snapshot: OccurrenceSnapshot) {
    meta.plan = None;
    meta.occurrence
        .get_or_insert(crate::workspace::sidecar::OccurrenceLineage::Legacy(
            snapshot,
        ));
}

/// Record every materialized occurrence staged in `charter` as a durable Plan
/// link in its sidecar, returning whether the sidecar changed. A resolved
/// occurrence already carries its frozen snapshot and is never relinked.
fn link_staged_occurrences(charter: &MarkdownCharter, sidecar: &mut CharterMetadata) -> bool {
    let mut changed = false;
    let links = occurrence_links(charter.actions.iter().map(|sourced| &sourced.action));
    for (occurrence_id, (plan_id, slot_key)) in links {
        let Some(uid) = charter
            .plans
            .iter()
            .find(|plan| plan.plan.id == plan_id)
            .and_then(|plan| plan.plan.external_id.clone())
        else {
            continue;
        };
        let meta = sidecar
            .actions
            .entry(occurrence_id.to_string())
            .or_default();
        let link = ActionPlanLink {
            uid,
            occurrence_key: Some(slot_key),
            extra: meta
                .plan
                .as_ref()
                .map(|link| link.extra.clone())
                .unwrap_or_default(),
        };
        if meta.occurrence.is_none() && meta.plan.as_ref() != Some(&link) {
            meta.plan = Some(link);
            changed = true;
        }
    }
    changed
}

/// A resolved occurrence no longer holds the token — the next may be stamped.
fn is_resolved(state: ActionState) -> bool {
    matches!(state, ActionState::Completed | ActionState::Cancelled)
}

/// Ensure every recurring plan carries exactly one live (unresolved) materialized
/// occurrence — the single token.
///
/// For a plan with no live token, render its active slot ([`next_active_slot`],
/// the next upcoming occurrence) and stage it: a real `.actions` line under the
/// plan's own charter, carrying its `(plan_id, slot)` link so the completion hook
/// can later target the master deviation. Mutated action files are recorded in
/// `dirty_actions`; the caller records the links in their sidecars
/// ([`link_staged_occurrences`]) and stages everything into one atomic batch.
///
/// Idempotent by construction: a plan whose token already exists unresolved is
/// skipped, and a deterministic occurrence id already present (in any state) is
/// never duplicated. A token resolved *outside* the completion hook (e.g. a raw
/// `[x]` edit) reads as not-live, so sync re-stamps the next slot — the safety net
/// under the eager completion path. Returns the number of tokens stamped.
fn ensure_active_occurrences_prepared(
    charters: &mut [MarkdownCharter],
    store: &mut PlansSyncStore,
    dirty_actions: &mut HashSet<PathBuf>,
    templates: &[SyncPlanTemplate],
    now: DateTime<Local>,
) -> Result<usize, WorkspaceError> {
    let mut stamped = 0;

    for charter_idx in 0..charters.len() {
        let plans = charters[charter_idx].plans.clone();
        for plan in &plans {
            let has_live_token = charters.iter().any(|charter| {
                charter.actions.iter().any(|sourced| {
                    let action = &sourced.action;
                    action.plan_id == Some(plan.plan.id)
                        && action.external_occurrence_key.is_some()
                        && !is_resolved(action.state)
                })
            });
            if has_live_token {
                continue;
            }
            if let Some(actions_file) = stage_prepared_plan_token(
                &mut charters[charter_idx],
                store,
                plan,
                None,
                templates,
                now,
            )? {
                dirty_actions.insert(actions_file);
                stamped += 1;
            }
        }
    }
    Ok(stamped)
}

fn stage_prepared_plan_token(
    charter: &mut MarkdownCharter,
    store: &mut PlansSyncStore,
    plan: &super::ics::ICSPlan,
    floor: Option<DateTime<Local>>,
    templates: &[SyncPlanTemplate],
    now: DateTime<Local>,
) -> Result<Option<PathBuf>, WorkspaceError> {
    if plan.plan.recurrence.is_none() {
        return Ok(None);
    }
    let Some(uid) = plan.plan.external_id.as_deref() else {
        return Ok(None);
    };
    let Some(slot) = next_active_slot(plan, floor, now) else {
        return Ok(None);
    };
    let occurrence = render_occurrence(plan, uid, slot);
    let occurrence_id = occurrence.id;
    if charter
        .actions
        .iter()
        .any(|action| action.action.id == occurrence_id)
    {
        return Ok(None);
    }
    // The slot key is the link the sidecar records for this token.
    if occurrence.external_occurrence_key.is_none() {
        return Err(WorkspaceError::Parse(format!(
            "rendered Plan {} occurrence has no occurrence key",
            plan.plan.id
        )));
    }
    let actions_file = charter.actions_file.clone().ok_or_else(|| {
        WorkspaceError::Parse(format!(
            "charter {} carries plans but has no actions_file to stamp into",
            charter.id
        ))
    })?;
    charter.actions.push(SourcedAction {
        action: occurrence.clone(),
        source_metadata: None,
    });

    if plan.plan.template_name.is_some()
        && let Some(template) = templates
            .iter()
            .find(|template| template.plan_id == plan.plan.id)
    {
        if template.steps.len() != template.generated_ids.len() {
            return Err(WorkspaceError::Parse(format!(
                "Plan {} template identity count does not match its steps",
                plan.plan.id
            )));
        }
        let generated_ids = template
            .steps
            .iter()
            .map(|step| step.id)
            .zip(template.generated_ids.iter().copied())
            .collect::<HashMap<_, _>>();
        for step in instantiate_template(
            &template.steps,
            |source_id| generated_ids[&source_id],
            Some(occurrence_id),
        ) {
            charter.actions.push(SourcedAction {
                action: step,
                source_metadata: None,
            });
        }
    }
    store.stamp(
        occurrence_id,
        SCHEDULED_AT_FIELD,
        &planned_start(occurrence.planned.as_ref()),
    )?;
    store.stamp(
        occurrence_id,
        SCHEDULED_END_FIELD,
        &planned_end(occurrence.planned.as_ref()),
    )?;
    if plan.component_kind == PlanComponentKind::VTodo {
        store.stamp(occurrence_id, STATE_FIELD, &occurrence.state)?;
        store.stamp(occurrence_id, TITLE_FIELD, &occurrence.name)?;
        store.stamp(occurrence_id, DESCRIPTION_FIELD, &occurrence.description)?;
        store.stamp(occurrence_id, PRIORITY_FIELD, &occurrence.priority)?;
        store.stamp(
            occurrence_id,
            CONTEXTS_FIELD,
            &normalized_contexts(occurrence.contexts.clone()),
        )?;
    }
    Ok(Some(actions_file))
}

fn parse_occurrence_key(key: &str) -> Option<DateTime<Local>> {
    chrono::NaiveDateTime::parse_from_str(key, "%Y%m%dT%H%M%SZ")
        .ok()
        .map(|naive| naive.and_utc().with_timezone(&Local))
}

fn locate_import_charter(
    charters: &[MarkdownCharter],
    import: &SyncImport,
) -> Result<usize, WorkspaceError> {
    charters
        .iter()
        .position(|charter| charter.plans_dir == import.plans_dir)
        .ok_or_else(|| {
            WorkspaceError::Parse(format!(
                "calendar collection '{}' has no owning charter; run `clearhead doctor`",
                import.plans_dir.display()
            ))
        })
}

/// Select the Action resource that owns a calendar import without touching the host.
pub fn sync_import_actions_file(charter: &MarkdownCharter, import: &SyncImport) -> PathBuf {
    charter.actions_file.clone().unwrap_or_else(|| {
        charter
            .md_file
            .as_ref()
            .map(|path| path.with_extension("actions"))
            .unwrap_or_else(|| {
                if import.plans_dir == Path::new(crate::workspace::ROOT_ANCHOR_STEM) {
                    PathBuf::from(crate::workspace::PRIMARY_ACTIONS_FILE)
                } else {
                    PathBuf::from(format!("{}.actions", import.charter_name))
                }
            })
    })
}

fn import_actions_file(charter: &mut MarkdownCharter, import: &SyncImport) -> PathBuf {
    let path = sync_import_actions_file(charter, import);
    charter.actions_file.get_or_insert_with(|| path.clone());
    path
}

fn action_from_projection(source: &PlanActionProjection) -> Action {
    Action {
        id: source.id,
        state: source.state,
        name: source.title.clone(),
        description: source.description.clone(),
        priority: source.priority,
        contexts: normalized_contexts(source.contexts.clone()),
        planned: with_planned_end(
            with_planned_start(None, source.scheduled_at),
            source.scheduled_end,
        ),
        completed_at: (source.state == ActionState::Completed)
            .then_some(source.completed_at)
            .flatten()
            .map(crate::domain::time::Bound::minute),
        ..Action::default()
    }
}

fn stamp_projection(
    store: &mut PlansSyncStore,
    source: &PlanActionProjection,
) -> Result<(), WorkspaceError> {
    store.stamp(source.id, UID_FIELD, &source.uid)?;
    store.stamp(source.id, SCHEDULED_AT_FIELD, &source.scheduled_at)?;
    store.stamp(source.id, SCHEDULED_END_FIELD, &source.scheduled_end)?;
    store.stamp(source.id, STATE_FIELD, &source.state)?;
    store.stamp(source.id, TITLE_FIELD, &source.title)?;
    store.stamp(source.id, DESCRIPTION_FIELD, &source.description)?;
    store.stamp(source.id, PRIORITY_FIELD, &source.priority)?;
    store.stamp(
        source.id,
        CONTEXTS_FIELD,
        &normalized_contexts(source.contexts.clone()),
    )?;
    Ok(())
}

/// Only agreed values advance a merge base; unresolved conflicts retain it.
pub(super) fn stamp_agreed<T: serde::Serialize>(
    store: &mut PlansSyncStore,
    id: Uuid,
    field: &str,
    outcome: &Reconcile<T>,
) -> Result<(), WorkspaceError> {
    match outcome {
        Reconcile::TakeAction(value)
        | Reconcile::TakeCalendar(value)
        | Reconcile::Converged(value) => store.stamp(id, field, value),
        Reconcile::NoOp | Reconcile::Conflict { .. } => Ok(()),
    }
}

#[allow(clippy::too_many_arguments)]
fn apply_value_outcome<T: Clone + serde::Serialize>(
    outcome: &Reconcile<T>,
    target: &mut T,
    id: Uuid,
    field_name: &str,
    field: SyncField,
    pushes: &mut Vec<SyncField>,
    store: &mut PlansSyncStore,
    applied: &mut AppliedSync,
) -> Result<(), WorkspaceError> {
    stamp_agreed(store, id, field_name, outcome)?;
    match outcome {
        Reconcile::NoOp => {}
        Reconcile::TakeAction(_) => {
            pushes.push(field);
            applied.take_action += 1;
        }
        Reconcile::TakeCalendar(value) => {
            *target = value.clone();
            applied.take_calendar += 1;
        }
        Reconcile::Converged(_) => applied.converged += 1,
        Reconcile::Conflict { .. } => applied.conflict += 1,
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn apply_time_outcome(
    outcome: &Reconcile<Time>,
    target: &mut Time,
    id: Uuid,
    field_name: &str,
    field: SyncField,
    pushes: &mut Vec<SyncField>,
    store: &mut PlansSyncStore,
    applied: &mut AppliedSync,
) -> Result<(), WorkspaceError> {
    apply_value_outcome(
        outcome, target, id, field_name, field, pushes, store, applied,
    )
}

fn apply_state_outcome(
    outcome: &Reconcile<ActionState>,
    calendar_completed_at: Time,
    action: &mut Action,
    id: Uuid,
    pushes: &mut Vec<SyncField>,
    store: &mut PlansSyncStore,
    applied: &mut AppliedSync,
) -> Result<(), WorkspaceError> {
    apply_value_outcome(
        outcome,
        &mut action.state,
        id,
        STATE_FIELD,
        SyncField::State,
        pushes,
        store,
        applied,
    )?;
    if matches!(outcome, Reconcile::TakeCalendar(_)) {
        // COMPLETED is auxiliary VTODO lifecycle data, not an independent
        // ClearHead sync field. Preserve the client's timestamp when present;
        // never invent one merely because sync happened now.
        action.completed_at = if action.state == ActionState::Completed {
            calendar_completed_at.map(crate::domain::time::Bound::minute)
        } else {
            None
        };
    }
    Ok(())
}

/// Render one standalone Action mirror from host-supplied source bytes.
pub fn render_action_mirror(
    content: Option<&str>,
    uid: &str,
    action: &Action,
    fields: &[SyncField],
    component_kind: PlanComponentKind,
) -> Result<String, WorkspaceError> {
    let Some(content) = content else {
        let mut calendar = Calendar::new().name("ClearHead Actions").done();
        match component_kind {
            PlanComponentKind::VTodo => {
                let mut todo = action_to_vtodo(action);
                todo.uid(uid);
                calendar.push(todo);
            }
            PlanComponentKind::VEvent => {
                let mut event = Event::new();
                event.uid(uid).summary(&action.name);
                if let Some(description) = &action.description {
                    event.description(description);
                }
                if let Some(value) = planned_start(action.planned.as_ref()) {
                    event.starts(value.with_timezone(&Utc));
                }
                set_event_end(&mut event, planned_end(action.planned.as_ref()));
                calendar.push(event);
            }
        }
        return Ok(super::ics_write::write(calendar));
    };

    let mut calendar: Calendar = content
        .parse()
        .map_err(|error: String| WorkspaceError::Parse(error))?;
    let mut found = false;
    for component in &mut calendar.components {
        match (component_kind, component) {
            (PlanComponentKind::VTodo, CalendarComponent::Todo(todo))
                if todo.get_uid() == Some(uid)
                    && todo.property_value("RECURRENCE-ID").is_none() =>
            {
                patch_todo(todo, action, fields);
                found = true;
                break;
            }
            (PlanComponentKind::VEvent, CalendarComponent::Event(event))
                if event.get_uid() == Some(uid)
                    && event.property_value("RECURRENCE-ID").is_none() =>
            {
                patch_event(event, action, fields);
                found = true;
                break;
            }
            _ => {}
        }
    }
    if !found {
        return Err(WorkspaceError::Parse(format!(
            "linked one-off Plan does not contain {component_kind} UID {uid}"
        )));
    }
    Ok(super::ics_write::write(calendar))
}

fn patch_event(event: &mut Event, action: &Action, fields: &[SyncField]) {
    let fields: HashSet<_> = fields.iter().copied().collect();
    if fields.contains(&SyncField::ScheduledAt) {
        event.remove_starts();
        if let Some(value) = planned_start(action.planned.as_ref()) {
            event.starts(value.with_timezone(&Utc));
        }
    }
    if fields.contains(&SyncField::ScheduledEnd) {
        set_event_end(event, planned_end(action.planned.as_ref()));
    }
    if fields.contains(&SyncField::Title) {
        event.summary(&action.name);
    }
    if fields.contains(&SyncField::Description) {
        event.remove_description();
        if let Some(value) = &action.description {
            event.description(value);
        }
    }
}

fn patch_todo(todo: &mut Todo, action: &Action, fields: &[SyncField]) {
    let fields: HashSet<_> = fields.iter().copied().collect();
    // A VTODO's end is a DURATION from its start, so moving the start alone
    // rewrites it to keep the calendar's end where it was.
    let calendar_end = scheduled_end(todo);
    if fields.contains(&SyncField::ScheduledAt) {
        todo.remove_starts();
        if let Some(value) = planned_start(action.planned.as_ref()) {
            todo.starts(value.with_timezone(&Utc));
        }
    }
    let end = if fields.contains(&SyncField::ScheduledEnd) {
        planned_end(action.planned.as_ref())
    } else {
        calendar_end
    };
    if fields.contains(&SyncField::ScheduledAt) || fields.contains(&SyncField::ScheduledEnd) {
        set_todo_end(todo, planned_start(action.planned.as_ref()), end);
    }
    if fields.contains(&SyncField::State) {
        todo.remove_status().remove_property("X-CLEARHEAD-STATUS");
        let status = match action.state {
            ActionState::NotStarted | ActionState::BlockedOrAwaiting => TodoStatus::NeedsAction,
            ActionState::InProgress => TodoStatus::InProcess,
            ActionState::Completed => TodoStatus::Completed,
            ActionState::Cancelled => TodoStatus::Cancelled,
        };
        todo.status(status);
        if action.state == ActionState::BlockedOrAwaiting {
            todo.add_property("X-CLEARHEAD-STATUS", "blocked");
        }
        todo.remove_completed();
        if action.state == ActionState::Completed
            && let Some(value) = action.completed_at
        {
            todo.completed(value.at().with_timezone(&Utc));
        }
    }
    if fields.contains(&SyncField::Title) {
        todo.summary(&action.name);
    }
    if fields.contains(&SyncField::Description) {
        todo.remove_description();
        if let Some(value) = &action.description {
            todo.description(value);
        }
    }
    if fields.contains(&SyncField::Priority) {
        todo.remove_priority();
        if let Some(value) = action.priority {
            todo.priority(value);
        }
    }
    if fields.contains(&SyncField::Contexts) {
        todo.remove_property("CATEGORIES")
            .remove_multi_property("CATEGORIES");
        if let Some(contexts) = &action.contexts {
            for context in contexts {
                todo.add_multi_property("CATEGORIES", context);
            }
        }
    }
}

fn locate_action(charters: &[MarkdownCharter], id: Uuid) -> Option<(usize, usize)> {
    charters
        .iter()
        .enumerate()
        .find_map(|(charter_idx, charter)| {
            charter
                .actions
                .iter()
                .position(|action| action.action.id == id)
                .map(|action_idx| (charter_idx, action_idx))
        })
}

fn render_actions(actions: &[SourcedAction]) -> Result<String, WorkspaceError> {
    let actions = actions
        .iter()
        .map(|action| action.action.clone())
        .collect::<Vec<_>>();
    format(&actions, OutputFormat::Actions, None, None).map_err(WorkspaceError::Actions)
}

/// Host-supplied recurring-plan resource used by pure calendar preparation.
#[derive(Clone, Debug)]
pub struct PlanResourceState {
    pub location: ResourceLocation,
    pub source: String,
    pub expected: ExpectedResource,
}

/// Prepare recurring-master roll-forward normalization without touching a host.
pub struct MasterRollforwardChanges {
    pub store: PlansSyncStore,
    pub calendar_writes: Vec<SyncCalendarWrite>,
    pub recorded: usize,
    pub store_changed: bool,
}

/// Interpret recurring-master anchor advances without assigning persistence.
pub fn prepare_master_rollforward_changes(
    mut store: PlansSyncStore,
    resources: &[PlanResourceState],
) -> Result<MasterRollforwardChanges, WorkspaceError> {
    let bases: HashMap<Uuid, DateTime<Local>> = store.field_bases(MASTER_DTSTART_FIELD)?;
    let mut calendar_writes = Vec::new();
    let mut recorded = 0usize;
    let mut store_changed = false;

    for resource in resources {
        let plans = parse_ics(&resource.source, Path::new(resource.location.path.as_str()))?;
        let mut rendered = resource.source.clone();
        let mut resource_dirty = false;
        for ics in plans {
            // Master advancement is a VTODO client compatibility behavior.
            // VEVENT DTSTART edits are ordinary calendar-side reschedules and
            // must never be reinterpreted as completed Action occurrences.
            if ics.component_kind != crate::config::PlanComponentKind::VTodo {
                continue;
            }
            let (Some(plan_uid), Some(current)) =
                (ics.plan.external_id.as_deref(), ics.plan.dtstart)
            else {
                continue;
            };
            if ics.plan.recurrence.is_none() {
                continue;
            }
            let plan_id = ics.plan.id;
            let Some(&base) = bases.get(&plan_id) else {
                store.stamp(plan_id, MASTER_DTSTART_FIELD, &current)?;
                store_changed = true;
                continue;
            };
            if current == base {
                continue;
            }
            let grid: Vec<DateTime<Local>> = ics
                .plan
                .expand_occurrences(base, 1000)
                .into_iter()
                .map(|date| date.with_timezone(&Local))
                .collect();
            let Some(index) = grid
                .iter()
                .position(|&date| date == current)
                .filter(|&index| index >= 1)
            else {
                store.stamp(plan_id, MASTER_DTSTART_FIELD, &current)?;
                store_changed = true;
                continue;
            };
            let completed_slots = grid[..index]
                .iter()
                .map(|&slot| (canonical_occurrence_key(slot), slot))
                .filter(|(key, _)| !ics.exdates.contains(key) && !ics.overrides.contains_key(key))
                .collect::<Vec<_>>();
            rendered = render_master_rollforward(&rendered, plan_uid, base, &completed_slots)?;
            resource_dirty = true;
            recorded += completed_slots.len();
        }
        if resource_dirty {
            calendar_writes.push(SyncCalendarWrite {
                location: resource.location.clone(),
                content: rendered,
            });
        }
    }
    Ok(MasterRollforwardChanges {
        store,
        calendar_writes,
        recorded,
        store_changed,
    })
}

pub fn prepare_master_rollforwards(
    store: PlansSyncStore,
    store_location: ResourceLocation,
    store_expected: ExpectedResource,
    resources: &[PlanResourceState],
) -> Result<(EffectBatch, usize), WorkspaceError> {
    let changes = prepare_master_rollforward_changes(store, resources)?;
    let mut effects = changes
        .calendar_writes
        .iter()
        .map(|write| Effect::Write {
            path: write.location.clone(),
            bytes: write.content.as_bytes().to_vec(),
        })
        .collect::<Vec<_>>();
    if changes.store_changed {
        effects.push(Effect::Write {
            path: store_location.clone(),
            bytes: serialize_plans_sync_store(&changes.store)?.into_bytes(),
        });
    }
    let mut preconditions = resources
        .iter()
        .map(|resource| ResourcePrecondition {
            path: resource.location.clone(),
            expected: resource.expected.clone(),
        })
        .collect::<Vec<_>>();
    preconditions.push(ResourcePrecondition {
        path: store_location,
        expected: store_expected,
    });
    let batch = EffectBatch::new(effects, preconditions)
        .map_err(|error| WorkspaceError::Actions(error.to_string()))?;
    Ok((batch, changes.recorded))
}

#[cfg(test)]
mod tests {
    use super::*;
    use chrono::TimeZone;

    fn t(day: u32) -> DateTime<Local> {
        Local.with_ymd_and_hms(2026, 4, day, 10, 0, 0).unwrap()
    }

    #[test]
    fn generic_three_way_table_and_first_sync() {
        assert_eq!(reconcile(&"a", Some(&"a"), Some(&"a")), Reconcile::NoOp);
        assert_eq!(
            reconcile(&"b", Some(&"a"), Some(&"a")),
            Reconcile::TakeAction("b")
        );
        assert_eq!(
            reconcile(&"a", Some(&"a"), Some(&"b")),
            Reconcile::TakeCalendar("b")
        );
        assert_eq!(
            reconcile(&"b", Some(&"a"), Some(&"b")),
            Reconcile::Converged("b")
        );
        assert!(matches!(
            reconcile(&"b", Some(&"a"), Some(&"c")),
            Reconcile::Conflict { .. }
        ));
        assert_eq!(reconcile(&"a", None, None), Reconcile::TakeAction("a"));
    }

    fn title_conflict(action_id: &str) -> SyncEntry {
        SyncEntry {
            action_id: Uuid::parse_str(action_id).unwrap(),
            uid: action_id.to_string(),
            occurrence_key: None,
            name: "Clash".into(),
            scheduled_at: Reconcile::NoOp,
            scheduled_end: Reconcile::NoOp,
            state: Reconcile::NoOp,
            title: Reconcile::Conflict {
                action: "mine".into(),
                calendar: "theirs".into(),
            },
            description: Reconcile::NoOp,
            priority: Reconcile::NoOp,
            contexts: Reconcile::NoOp,
            calendar_completed_at: None,
        }
    }

    fn two_conflicts() -> SyncReport {
        SyncReport {
            entries: vec![
                title_conflict("019baaec-00b6-7991-be34-94b68212619a"),
                title_conflict("019bffff-0000-7000-8000-000000000001"),
            ],
            ..SyncReport::default()
        }
    }

    fn choice(action: Option<&str>) -> SyncConflictChoice {
        SyncConflictChoice {
            prefer: SyncConflictResolution::PreferCalendar,
            action: action.map(String::from),
        }
    }

    #[test]
    fn an_unscoped_choice_resolves_every_conflict() {
        let report = two_conflicts()
            .resolve_conflicts(Some(&choice(None)))
            .unwrap();
        assert_eq!(report.tally().conflict, 0);
    }

    #[test]
    fn a_scoped_choice_resolves_only_the_selected_action() {
        let report = two_conflicts()
            .resolve_conflicts(Some(&choice(Some("#019bff"))))
            .unwrap();
        assert_eq!(
            report.entries[0].title,
            title_conflict("019baaec-00b6-7991-be34-94b68212619a").title
        );
        assert_eq!(
            report.entries[1].title,
            Reconcile::TakeCalendar("theirs".into())
        );
    }

    #[test]
    fn a_scoped_choice_must_name_one_conflicting_action() {
        let unknown = two_conflicts().resolve_conflicts(Some(&choice(Some("#ffff"))));
        assert!(
            unknown
                .unwrap_err()
                .to_string()
                .contains("no unresolved calendar conflict")
        );

        let mut report = two_conflicts();
        report.entries[1].title = Reconcile::NoOp;
        let settled = report.resolve_conflicts(Some(&choice(Some("#019bff"))));
        assert!(
            settled.is_err(),
            "an action without a conflict is not selectable"
        );

        let ambiguous = two_conflicts().resolve_conflicts(Some(&choice(Some("#019b"))));
        assert!(ambiguous.unwrap_err().to_string().contains("more than one"));
    }

    #[cfg(feature = "formatting")] // writes canonical .actions
    #[test]
    fn prepare_sync_persists_plan_link_with_sidecar_precondition() {
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261b1").unwrap();
        let actions_file = PathBuf::from("charters/inbox.actions");
        let mut charter: MarkdownCharter = crate::domain::Charter {
            title: "Inbox".into(),
            alias: Some("inbox".into()),
            actions: vec![Action {
                id: action_id,
                name: "Linked".into(),
                ..Default::default()
            }],
            ..Default::default()
        }
        .into();
        charter.actions_file = Some(actions_file.clone());
        let action_location = ResourceLocation::workspace(
            crate::workspace::WorkspacePath::new("charters/inbox.actions").unwrap(),
        );
        let sidecar_location = ResourceLocation::workspace(
            crate::workspace::WorkspacePath::new("charters/.inbox.json").unwrap(),
        );
        let store_location = ResourceLocation::workspace(
            crate::workspace::WorkspacePath::new("sync/plans.json").unwrap(),
        );
        let input = CalendarSyncPreparationInput {
            workspace: Workspace::from_parts(
                PathBuf::from("/workspace"),
                None,
                None,
                Uuid::now_v7().to_string(),
                vec![charter],
            ),
            store: PlansSyncStore::new(Path::new("/plans")),
            action_resources: vec![SyncActionResourceState {
                actions_file,
                location: action_location,
                expected: ExpectedResource::Revision(crate::workspace::ResourceRevision::new(
                    "actions-revision",
                )),
                sidecar_location: sidecar_location.clone(),
                sidecar_expected: ExpectedResource::Missing,
                sidecar: CharterMetadata::default(),
            }],
            plan_links: vec![SyncPlanLink {
                action_id,
                uid: "foreign@example.com".into(),
            }],
            plan_unlinks: vec![],
            mirror_resources: vec![],
            calendar_writes: vec![],
            habit_writes: vec![],
            habit_series: HabitSeriesInput::default(),
            codec_migrations: vec![],
            templates: vec![],
            observed_resources: vec![],
            now: t(20),
            store_location,
            store_expected: ExpectedResource::Missing,
        };

        let (batch, _outcome) = prepare_sync(input, &SyncReport::default()).unwrap();

        // The sidecar write carrying the UID is the observable evidence that the
        // action was linked to the foreign plan (the old assertion inspected the
        // speculative next_state; the effect is now the source of truth).
        assert!(batch.effects().iter().any(|effect| {
            matches!(
                effect,
                Effect::Write { path, bytes }
                    if path == &sidecar_location
                        && String::from_utf8_lossy(bytes).contains("foreign@example.com")
            )
        }));
        assert!(batch.preconditions().iter().any(|precondition| {
            precondition.path == sidecar_location
                && precondition.expected == ExpectedResource::Missing
        }));
    }

    #[cfg(feature = "formatting")] // writes canonical .actions
    #[test]
    fn prepare_sync_unlinks_action_sidecar_calendar_and_store_in_one_guarded_batch() {
        let action_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261b2").unwrap();
        let actions_file = PathBuf::from("charters/inbox.actions");
        let mut charter: MarkdownCharter = crate::domain::Charter {
            title: "Inbox".into(),
            alias: Some("inbox".into()),
            actions: vec![Action {
                id: action_id,
                name: "Linked".into(),
                planned: with_planned_end(with_planned_start(None, Some(t(20))), Some(t(21))),
                plan_id: Some(plan_id_from_ics_uid("foreign@example.com")),
                ..Default::default()
            }],
            ..Default::default()
        }
        .into();
        charter.actions_file = Some(actions_file.clone());
        let action_location = ResourceLocation::workspace(
            crate::workspace::WorkspacePath::new("charters/inbox.actions").unwrap(),
        );
        let sidecar_location = ResourceLocation::workspace(
            crate::workspace::WorkspacePath::new("charters/.inbox.json").unwrap(),
        );
        let calendar_location = ResourceLocation::external_plans(
            crate::workspace::WorkspacePath::new("inbox/transport.ics").unwrap(),
        );
        let store_location = ResourceLocation::workspace(
            crate::workspace::WorkspacePath::new("sync/plans.json").unwrap(),
        );
        let mut sidecar = CharterMetadata::default();
        sidecar.actions.insert(
            action_id.to_string(),
            ActionMeta {
                plan: Some(ActionPlanLink {
                    uid: "foreign@example.com".into(),
                    occurrence_key: None,
                    extra: Default::default(),
                }),
                ..Default::default()
            },
        );
        let mut store = PlansSyncStore::new(Path::new("/plans"));
        store
            .stamp(action_id, UID_FIELD, &"foreign@example.com")
            .unwrap();
        store.stamp_scheduled_at(action_id, Some(t(20)));
        let input = CalendarSyncPreparationInput {
            workspace: Workspace::from_parts(
                PathBuf::from("/workspace"),
                None,
                None,
                Uuid::now_v7().to_string(),
                vec![charter],
            ),
            store,
            action_resources: vec![SyncActionResourceState {
                actions_file,
                location: action_location.clone(),
                expected: ExpectedResource::Revision(crate::workspace::ResourceRevision::new(
                    "actions-revision",
                )),
                sidecar_location: sidecar_location.clone(),
                sidecar_expected: ExpectedResource::Revision(
                    crate::workspace::ResourceRevision::new("sidecar-revision"),
                ),
                sidecar,
            }],
            plan_links: vec![],
            plan_unlinks: vec![SyncPlanUnlink {
                action_id,
                calendar_location: Some(calendar_location.clone()),
            }],
            mirror_resources: vec![SyncMirrorResourceState {
                action_id,
                location: calendar_location.clone(),
                expected: ExpectedResource::Revision(crate::workspace::ResourceRevision::new(
                    "calendar-revision",
                )),
                source: Some("calendar".into()),
                component_kind: PlanComponentKind::VEvent,
            }],
            calendar_writes: vec![],
            habit_writes: vec![],
            habit_series: HabitSeriesInput::default(),
            codec_migrations: vec![],
            templates: vec![],
            observed_resources: vec![],
            now: t(20),
            store_location: store_location.clone(),
            store_expected: ExpectedResource::Revision(crate::workspace::ResourceRevision::new(
                "store-revision",
            )),
        };

        let (batch, _outcome) = prepare_sync(input, &SyncReport::default()).unwrap();

        // The action write must clear scheduling and the plan link (previously
        // read off the speculative next_state; now asserted on emitted bytes).
        let action_bytes = batch
            .effects()
            .iter()
            .find_map(|effect| match effect {
                Effect::Write { path, bytes } if path == &action_location => Some(bytes.clone()),
                _ => None,
            })
            .expect("a write to the action file");
        let written = crate::workspace::parse_actions(&String::from_utf8(action_bytes).unwrap())
            .expect("action write parses");
        assert!(planned_start(written[0].planned.as_ref()).is_none());
        assert!(written[0].plan_id.is_none());

        // The store write must no longer key the unlinked action.
        let store_bytes = batch
            .effects()
            .iter()
            .find_map(|effect| match effect {
                Effect::Write { path, bytes } if path == &store_location => Some(bytes.clone()),
                _ => None,
            })
            .expect("a write to the sync store");
        assert!(!String::from_utf8_lossy(&store_bytes).contains(&action_id.to_string()));

        for location in [
            &action_location,
            &sidecar_location,
            &calendar_location,
            &store_location,
        ] {
            assert!(
                batch
                    .preconditions()
                    .iter()
                    .any(|precondition| &precondition.path == location),
                "missing stale precondition for {location}"
            );
        }
        assert!(
            batch.effects().iter().any(
                |effect| matches!(effect, Effect::Remove { path } if path == &calendar_location)
            )
        );
        assert!(batch.effects().iter().any(
            |effect| matches!(effect, Effect::Write { path, .. } if path == &action_location)
        ));
        assert!(batch.effects().iter().any(
            |effect| matches!(effect, Effect::Write { path, .. } if path == &sidecar_location)
        ));
        assert!(
            batch.effects().iter().any(
                |effect| matches!(effect, Effect::Write { path, .. } if path == &store_location)
            )
        );
    }

    #[test]
    fn nullable_field_distinguishes_resource_absence_from_missing_value() {
        let none: Time = None;
        assert_eq!(
            reconcile(&none, None, Some(&none)),
            Reconcile::Converged(None)
        );
        assert_eq!(reconcile(&none, None, None), Reconcile::TakeAction(None));
    }

    fn model_with(action: Action) -> DomainModel {
        DomainModel {
            objectives: vec![],
            charters: vec![crate::domain::Charter {
                actions: vec![action],
                ..Default::default()
            }],
        }
    }

    #[test]
    fn one_off_planner_creates_only_unlinked_scheduled_actions() {
        let scheduled_id = Uuid::now_v7();
        let unscheduled_id = Uuid::now_v7();
        let model = DomainModel {
            objectives: vec![],
            charters: vec![crate::domain::Charter {
                actions: vec![
                    Action {
                        id: scheduled_id,
                        name: "Scheduled".into(),
                        planned: with_planned_start(None, Some(t(20))),
                        priority: Some(2),
                        ..Default::default()
                    },
                    Action {
                        id: unscheduled_id,
                        name: "Local".into(),
                        ..Default::default()
                    },
                ],
                ..Default::default()
            }],
        };

        let report =
            plan_one_off_sync(&model, &PlansSyncStore::new(Path::new("/tmp/plans")), &[]).unwrap();

        assert_eq!(report.entries.len(), 1);
        let entry = &report.entries[0];
        assert_eq!(entry.action_id, scheduled_id);
        assert_eq!(entry.uid, scheduled_id.to_string());
        assert_eq!(entry.scheduled_at, Reconcile::TakeAction(Some(t(20))));
        assert_eq!(entry.priority, Reconcile::TakeAction(Some(2)));
    }

    #[test]
    fn one_off_join_uses_plan_identity_not_foreign_uid_as_action_identity() {
        let uid = "foreign-plan@example.com";
        let plan = parse_ics(
            &format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Foreign\r\nDTSTART:20260420T100000Z\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
            ),
            Path::new("foreign.ics"),
        )
        .unwrap()
        .remove(0);
        let action_id = Uuid::now_v7();
        assert_ne!(action_id.to_string(), uid);
        let action = Action {
            id: action_id,
            plan_id: Some(plan.plan.id),
            name: "Foreign".into(),
            planned: with_planned_start(None, plan.plan.dtstart),
            ..Default::default()
        };

        let report = plan_one_off_sync(
            &model_with(action),
            &PlansSyncStore::new(Path::new("/tmp/plans")),
            &[plan],
        )
        .unwrap();

        assert_eq!(report.entries.len(), 1);
        assert_eq!(report.entries[0].action_id, action_id);
        assert_eq!(report.entries[0].uid, uid);
    }

    #[test]
    fn one_off_vtodo_reconciles_the_full_task_profile() {
        let uid = "task@example.com";
        let plan = parse_ics(
            &format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{uid}\r\nSUMMARY:Calendar title\r\nDESCRIPTION:Calendar description\r\nDTSTART:20260421T100000Z\r\nDUE:20260422T100000Z\r\nSTATUS:COMPLETED\r\nCOMPLETED:20260422T110000Z\r\nPRIORITY:2\r\nCATEGORIES:calendar,home\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"
            ),
            Path::new("task.ics"),
        )
        .unwrap()
        .remove(0);
        let id = Uuid::now_v7();
        let base_time = Some(t(20));
        let action = Action {
            id,
            plan_id: Some(plan.plan.id),
            name: "Base title".into(),
            description: Some("Base description".into()),
            planned: with_planned_end(with_planned_start(None, base_time), base_time),
            state: ActionState::NotStarted,
            priority: Some(5),
            contexts: Some(vec!["base".into()]),
            ..Default::default()
        };
        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        store.stamp(id, SCHEDULED_AT_FIELD, &base_time).unwrap();
        store.stamp(id, SCHEDULED_END_FIELD, &base_time).unwrap();
        store
            .stamp(id, STATE_FIELD, &ActionState::NotStarted)
            .unwrap();
        store.stamp(id, TITLE_FIELD, &"Base title").unwrap();
        store
            .stamp(id, DESCRIPTION_FIELD, &Some("Base description".to_string()))
            .unwrap();
        store.stamp(id, PRIORITY_FIELD, &Some(5_u32)).unwrap();
        store
            .stamp(id, CONTEXTS_FIELD, &Some(vec!["base".to_string()]))
            .unwrap();

        let entry = plan_one_off_sync(&model_with(action), &store, &[plan])
            .unwrap()
            .entries
            .remove(0);
        assert!(matches!(entry.scheduled_at, Reconcile::TakeCalendar(_)));
        assert!(matches!(entry.scheduled_end, Reconcile::TakeCalendar(_)));
        assert_eq!(entry.state, Reconcile::TakeCalendar(ActionState::Completed));
        assert_eq!(
            entry.title,
            Reconcile::TakeCalendar("Calendar title".into())
        );
        assert_eq!(
            entry.description,
            Reconcile::TakeCalendar(Some("Calendar description".into()))
        );
        assert_eq!(entry.priority, Reconcile::TakeCalendar(Some(2)));
        assert_eq!(
            entry.contexts,
            Reconcile::TakeCalendar(Some(vec!["calendar".into(), "home".into()]))
        );
        assert!(entry.calendar_completed_at.is_some());
    }

    #[test]
    fn one_off_vevent_reconciles_schedule_name_and_description_only() {
        let uid = "event@example.com";
        let plan = parse_ics(
            &format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Calendar display\r\nDESCRIPTION:Calendar display description\r\nDTSTART:20260421T100000Z\r\nDTEND:20260422T100000Z\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
            ),
            Path::new("event.ics"),
        )
        .unwrap()
        .remove(0);
        let id = Uuid::now_v7();
        let base_time = Some(t(20));
        let action = Action {
            id,
            plan_id: Some(plan.plan.id),
            name: "Local title".into(),
            description: Some("Local description".into()),
            planned: with_planned_end(with_planned_start(None, base_time), base_time),
            state: ActionState::InProgress,
            priority: Some(1),
            contexts: Some(vec!["local".into()]),
            ..Default::default()
        };
        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        store.stamp(id, SCHEDULED_AT_FIELD, &base_time).unwrap();
        store.stamp(id, SCHEDULED_END_FIELD, &base_time).unwrap();
        store.stamp(id, TITLE_FIELD, &"Local title").unwrap();
        store
            .stamp(
                id,
                DESCRIPTION_FIELD,
                &Some("Local description".to_string()),
            )
            .unwrap();

        let entry = plan_one_off_sync(&model_with(action), &store, &[plan])
            .unwrap()
            .entries
            .remove(0);
        assert!(matches!(entry.scheduled_at, Reconcile::TakeCalendar(_)));
        assert!(matches!(entry.scheduled_end, Reconcile::TakeCalendar(_)));
        assert_eq!(
            entry.title,
            Reconcile::TakeCalendar("Calendar display".into())
        );
        assert_eq!(
            entry.description,
            Reconcile::TakeCalendar(Some("Calendar display description".into()))
        );
        assert_eq!(entry.state, Reconcile::NoOp);
        assert_eq!(entry.priority, Reconcile::NoOp);
        assert_eq!(entry.contexts, Reconcile::NoOp);
    }

    #[test]
    fn one_off_vevent_without_a_merge_base_keeps_the_action_name() {
        let uid = "event@example.com";
        let plan = parse_ics(
            &format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Calendar display\r\nDTSTART:20260421T100000Z\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
            ),
            Path::new("event.ics"),
        )
        .unwrap()
        .remove(0);
        let id = Uuid::now_v7();
        let action = Action {
            id,
            plan_id: Some(plan.plan.id),
            name: "Local title".into(),
            planned: with_planned_start(None, Some(t(21))),
            ..Default::default()
        };
        let store = PlansSyncStore::new(Path::new("/tmp/plans"));

        let entry = plan_one_off_sync(&model_with(action), &store, &[plan])
            .unwrap()
            .entries
            .remove(0);
        assert_eq!(entry.title, Reconcile::TakeAction("Local title".into()));
        assert_eq!(entry.description, Reconcile::Converged(None));
    }

    #[test]
    fn vevent_mirror_patch_writes_name_and_description() {
        let uid = "event@example.com";
        let source = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Old\r\nDESCRIPTION:Old description\r\nDTSTART:20260421T100000Z\r\nX-VENDOR-KEEP:yes\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
        );
        let action = Action {
            name: "New".into(),
            description: Some("New description".into()),
            planned: with_planned_start(None, Some(t(21))),
            ..Default::default()
        };

        let output = render_action_mirror(
            Some(&source),
            uid,
            &action,
            &[SyncField::Title, SyncField::Description],
            PlanComponentKind::VEvent,
        )
        .unwrap();
        assert!(output.contains("SUMMARY:New\r\n"));
        assert!(output.contains("DESCRIPTION:New description"));
        assert!(!output.contains("Old"));
        assert!(output.contains("X-VENDOR-KEEP:yes"));
    }

    #[test]
    fn one_off_planner_excludes_recurring_plans_and_occurrence_actions() {
        let mut recurring = parse_ics(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:series@example.com\r\nSUMMARY:Series\r\nDTSTART:20260421T100000Z\r\nRRULE:FREQ=DAILY\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n",
            Path::new("series.ics"),
        )
        .unwrap()
        .remove(0);
        let recurring_action = Action {
            plan_id: Some(recurring.plan.id),
            name: "Series".into(),
            planned: with_planned_start(None, recurring.plan.dtstart),
            ..Default::default()
        };
        assert!(
            plan_one_off_sync(
                &model_with(recurring_action),
                &PlansSyncStore::new(Path::new("/tmp/plans")),
                &[recurring.clone()],
            )
            .unwrap()
            .entries
            .is_empty()
        );

        recurring.plan.recurrence = None;
        let occurrence = Action {
            plan_id: Some(recurring.plan.id),
            external_occurrence_key: Some("20260421T100000Z".into()),
            name: "Occurrence".into(),
            planned: with_planned_start(None, recurring.plan.dtstart),
            ..Default::default()
        };
        assert!(
            plan_one_off_sync(
                &model_with(occurrence),
                &PlansSyncStore::new(Path::new("/tmp/plans")),
                &[recurring],
            )
            .unwrap()
            .entries
            .is_empty()
        );
    }

    #[test]
    fn recurring_occurrence_calendar_move_pulls_without_changing_identity() {
        let slot = t(20);
        let moved = t(22);
        let uid = "series@example.com";
        let key = canonical_occurrence_key(slot);
        let source = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Series\r\nDTSTART:{}\r\nRRULE:FREQ=DAILY\r\nEND:VEVENT\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nRECURRENCE-ID:{key}\r\nSUMMARY:Series\r\nDTSTART:{}\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n",
            slot.with_timezone(&Utc).format("%Y%m%dT%H%M%SZ"),
            moved.with_timezone(&Utc).format("%Y%m%dT%H%M%SZ"),
        );
        let plan = parse_ics(&source, Path::new("series.ics"))
            .unwrap()
            .remove(0);
        let occurrence_id = super::super::ics::occurrence_action_id(uid, &key);
        let action = Action {
            id: occurrence_id,
            name: "Series".into(),
            planned: with_planned_start(None, Some(slot)),
            plan_id: Some(plan.plan.id),
            external_occurrence_key: Some(key.clone()),
            ..Default::default()
        };
        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        store.stamp_scheduled_at(occurrence_id, Some(slot));

        let report = plan_recurring_occurrence_sync(&model_with(action), &store, &[plan]).unwrap();
        assert_eq!(report.entries.len(), 1);
        assert_eq!(report.entries[0].action_id, occurrence_id);
        assert_eq!(
            report.entries[0].occurrence_key.as_deref(),
            Some(key.as_str())
        );
        assert_eq!(
            report.entries[0].scheduled_at,
            Reconcile::TakeCalendar(Some(moved))
        );
    }

    #[test]
    fn recurring_occurrence_action_move_pushes_matching_slot() {
        let slot = t(20);
        let moved = t(23);
        let uid = "series@example.com";
        let key = canonical_occurrence_key(slot);
        let source = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nSUMMARY:Series\r\nDTSTART:{}\r\nRRULE:FREQ=DAILY\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n",
            slot.with_timezone(&Utc).format("%Y%m%dT%H%M%SZ"),
        );
        let plan = parse_ics(&source, Path::new("series.ics"))
            .unwrap()
            .remove(0);
        let occurrence_id = super::super::ics::occurrence_action_id(uid, &key);
        let action = Action {
            id: occurrence_id,
            name: "Series".into(),
            planned: with_planned_start(None, Some(moved)),
            plan_id: Some(plan.plan.id),
            external_occurrence_key: Some(key.clone()),
            ..Default::default()
        };
        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        store.stamp_scheduled_at(occurrence_id, Some(slot));

        let report = plan_recurring_occurrence_sync(&model_with(action), &store, &[plan]).unwrap();
        assert_eq!(
            report.entries[0].scheduled_at,
            Reconcile::TakeAction(Some(moved))
        );
        assert_eq!(
            report.entries[0].occurrence_key.as_deref(),
            Some(key.as_str())
        );
    }

    #[test]
    fn patch_preserves_vendor_properties_and_alarms() {
        let id = Uuid::new_v4();
        let mut calendar: Calendar = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{id}\r\nSUMMARY:Old\r\nX-APPLE-SORT-ORDER:7\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT5M\r\nDESCRIPTION:Alarm\r\nEND:VALARM\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"
        ).parse().unwrap();
        let action = Action {
            id,
            name: "New".into(),
            ..Default::default()
        };
        let CalendarComponent::Todo(todo) = &mut calendar.components[0] else {
            panic!()
        };
        patch_todo(todo, &action, &[SyncField::Title]);
        let output = calendar.to_string();
        assert!(output.contains("SUMMARY:New"));
        assert!(output.contains("X-APPLE-SORT-ORDER:7"));
        assert!(output.contains("BEGIN:VALARM"));
    }

    #[test]
    fn a_one_off_rename_keeps_the_peers_alarm_free_of_dtstamp_and_escapes_text() {
        let id = Uuid::new_v4();
        let source = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//phone//EN\r\nBEGIN:VEVENT\r\nUID:{id}\r\nDTSTAMP:20261201T000000Z\r\nDTSTART:20261210T090000Z\r\nSUMMARY:Old\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT5M\r\nDESCRIPTION:Alarm\r\nEND:VALARM\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
        );
        let action = Action {
            id,
            name: "Call Sam, then Kim; done".into(),
            ..Default::default()
        };
        let output = render_action_mirror(
            Some(&source),
            &id.to_string(),
            &action,
            &[SyncField::Title],
            PlanComponentKind::VEvent,
        )
        .unwrap();
        let alarm =
            &output[output.find("BEGIN:VALARM").unwrap()..output.find("END:VALARM").unwrap()];
        assert!(!alarm.contains("DTSTAMP"), "{output}");
        assert!(
            output.contains("SUMMARY:Call Sam\\, then Kim\\; done"),
            "{output}"
        );
        assert_eq!(output.matches("DTSTAMP").count(), 1, "{output}");
    }

    #[test]
    fn imported_vtodo_preserves_every_owned_action_field() {
        let completed_at = t(30);
        let source = PlanActionProjection {
            id: Uuid::now_v7(),
            uid: "foreign@example.com".to_string(),
            scheduled_at: Some(t(20)),
            scheduled_end: Some(t(25)),
            state: ActionState::Completed,
            title: "Imported title".to_string(),
            description: Some("Imported description".to_string()),
            priority: Some(3),
            contexts: Some(vec!["errands".to_string(), "home".to_string()]),
            completed_at: Some(completed_at),
        };

        let action = action_from_projection(&source);

        assert_eq!(
            action,
            Action {
                id: source.id,
                state: source.state,
                name: source.title,
                description: source.description,
                priority: source.priority,
                contexts: source.contexts,
                planned: with_planned_end(
                    with_planned_start(None, source.scheduled_at),
                    source.scheduled_end
                ),
                completed_at: Some(crate::domain::time::Bound::minute(completed_at)),
                ..Action::default()
            }
        );
    }

    #[test]
    fn calendar_imports_contribute_to_the_take_calendar_tally() {
        let report = SyncReport {
            imports: vec![SyncImport {
                action: PlanActionProjection {
                    id: Uuid::now_v7(),
                    uid: "foreign@example.com".to_string(),
                    scheduled_at: None,
                    scheduled_end: None,
                    state: ActionState::NotStarted,
                    title: "Imported".to_string(),
                    description: None,
                    priority: None,
                    contexts: None,
                    completed_at: None,
                },
                plans_dir: PathBuf::from("next"),
                charter_name: "workspace".to_string(),
            }],
            ..SyncReport::default()
        };

        assert_eq!(
            report.tally(),
            SyncTally {
                take_calendar: 1,
                ..SyncTally::default()
            }
        );
    }

    // ---- ensure_active_occurrences: single-token stamping ----

    /// One charter holding one weekly recurring plan, no materialized actions yet.
    /// Returns the charters, the plan id, and its UID.
    #[cfg(feature = "formatting")]
    fn weekly_charter(dtstart: DateTime<Local>) -> (Vec<MarkdownCharter>, Uuid, String) {
        use crate::domain::{Plan, Recurrence};
        use std::collections::{BTreeMap, BTreeSet};

        let plan_id = Uuid::now_v7();
        let uid = "review@example.com".to_string();
        let plan = Plan {
            id: plan_id,
            name: "weekly review".into(),
            external_id: Some(uid.clone()),
            dtstart: Some(dtstart),
            recurrence: Some(Recurrence {
                frequency: "weekly".into(),
                ..Default::default()
            }),
            ..Default::default()
        };
        let ics = crate::workspace::calendar::ics::ICSPlan {
            path: PathBuf::from("review.ics"),
            plan,
            component_kind: crate::config::PlanComponentKind::VTodo,
            schedule_end: None,
            task_fields: None,
            exdates: BTreeSet::new(),
            overrides: BTreeMap::new(),
        };
        let charter = MarkdownCharter {
            base: None,
            habits: vec![],
            habits_file: None,
            habit_sources: Default::default(),
            id: Uuid::now_v7(),
            id_source: crate::workspace::CharterIdSource::Ephemeral,
            title: "health".into(),
            description: None,
            alias: None,
            parent: None,
            objectives: None,
            state: None,
            plans: vec![ics],
            actions: Vec::new(),
            md_file: None,
            actions_file: Some(PathBuf::from("health.actions")),
            plans_dir: PathBuf::from("weekly"),
        };
        (vec![charter], plan_id, uid)
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn staging_one_off_plan_never_creates_an_occurrence_token() {
        for component in [PlanComponentKind::VEvent, PlanComponentKind::VTodo] {
            for floor in [None, Some(t(5))] {
                let (mut charters, _, _) = weekly_charter(t(20));
                let mut plan = charters[0].plans[0].clone();
                plan.component_kind = component;
                plan.plan.recurrence = None;
                let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));

                let staged = stage_prepared_plan_token(
                    &mut charters[0],
                    &mut store,
                    &plan,
                    floor,
                    &[],
                    t(5),
                )
                .unwrap();

                assert!(staged.is_none(), "{component:?}, floor {floor:?}");
                assert!(charters[0].actions.is_empty());
                assert!(store.actions.is_empty());
            }
        }
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn stamps_one_token_then_is_idempotent() {
        let dtstart = t(5);
        let now = t(20);
        let (mut charters, plan_id, uid) = weekly_charter(dtstart);
        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        let mut dirty = HashSet::new();
        let n = ensure_active_occurrences_prepared(&mut charters, &mut store, &mut dirty, &[], now)
            .unwrap();
        assert_eq!(n, 1, "a fresh recurring plan gets exactly one token");
        assert_eq!(charters[0].actions.len(), 1);

        let occ = &charters[0].actions[0].action;
        assert!(!is_resolved(occ.state));
        let slot = planned_start(occ.planned.as_ref()).unwrap();
        assert!(
            slot >= now,
            "the token is the next upcoming slot, never a past one"
        );
        let key = canonical_occurrence_key(slot);
        assert_eq!(
            occ.id,
            crate::workspace::calendar::ics::occurrence_action_id(&uid, &key)
        );
        assert_eq!(occurrence_links([occ]).get(&occ.id), Some(&(plan_id, key)));
        assert!(dirty.contains(Path::new("health.actions")));

        // Second run while the token is live and unresolved → nothing new.
        let again =
            ensure_active_occurrences_prepared(&mut charters, &mut store, &mut dirty, &[], now)
                .unwrap();
        assert_eq!(again, 0, "idempotent while the token is live");
        assert_eq!(charters[0].actions.len(), 1);
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn staged_token_links_in_the_sidecar_until_frozen() {
        let (mut charters, _, uid) = weekly_charter(t(5));
        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        ensure_active_occurrences_prepared(
            &mut charters,
            &mut store,
            &mut HashSet::new(),
            &[],
            t(20),
        )
        .unwrap();
        let token = charters[0].actions[0].action.clone();
        let key = token.id.to_string();

        let mut sidecar = CharterMetadata::default();
        assert!(link_staged_occurrences(&charters[0], &mut sidecar));
        assert_eq!(
            sidecar.actions[&key].plan,
            Some(ActionPlanLink {
                uid,
                occurrence_key: token.external_occurrence_key.clone(),
                extra: Default::default(),
            })
        );
        assert!(
            !link_staged_occurrences(&charters[0], &mut sidecar),
            "an unchanged link is not rewritten"
        );

        let plan = charters[0].plans[0].clone();
        let slot = token.external_occurrence_key.clone().unwrap();
        let meta = sidecar.actions.get_mut(&key).unwrap();
        freeze_occurrence_link(
            meta,
            occurrence_snapshot(&plan, &slot, planned_start(token.planned.as_ref())),
        );
        assert!(meta.plan.is_none() && meta.occurrence.is_some());
        assert!(
            !link_staged_occurrences(&charters[0], &mut sidecar),
            "a frozen occurrence is never relinked"
        );
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn each_recurring_plan_gets_its_own_live_token() {
        let (mut charters, first_plan_id, _) = weekly_charter(t(5));
        let mut second_plan = charters[0].plans[0].clone();
        second_plan.plan.id = Uuid::now_v7();
        second_plan.plan.external_id = Some("second-review@example.com".to_string());
        second_plan.path = PathBuf::from("second-review.ics");
        let second_plan_id = second_plan.plan.id;
        charters[0].plans.push(second_plan);

        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        let mut dirty = HashSet::new();
        let first_plan = charters[0].plans[0].clone();
        stage_prepared_plan_token(&mut charters[0], &mut store, &first_plan, None, &[], t(20))
            .unwrap()
            .expect("first plan token should stamp");

        let stamped =
            ensure_active_occurrences_prepared(&mut charters, &mut store, &mut dirty, &[], t(20))
                .unwrap();

        assert_eq!(stamped, 1, "only the second plan still needs a token");
        let linked_plans: HashSet<_> =
            occurrence_links(charters[0].actions.iter().map(|sourced| &sourced.action))
                .into_values()
                .map(|(plan_id, _)| plan_id)
                .collect();
        assert_eq!(linked_plans, HashSet::from([first_plan_id, second_plan_id]));
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn resolved_token_advances_by_jump_forward() {
        // Safety net: a token resolved outside the completion hook (a raw `[x]`
        // edit) reads as not-live, so a later sync stamps the next slot >= now,
        // jumping past whatever was missed. Exactly one live token at all times.
        let dtstart = t(5);
        let (mut charters, _plan_id, _uid) = weekly_charter(dtstart);
        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        let mut dirty = HashSet::new();
        ensure_active_occurrences_prepared(&mut charters, &mut store, &mut dirty, &[], t(6))
            .unwrap();
        let first_slot = planned_start(charters[0].actions[0].action.planned.as_ref()).unwrap();
        charters[0].actions[0].action.state = ActionState::Completed; // resolved by hand
        charters[0].actions.push(SourcedAction {
            action: Action {
                name: "unrelated open action".to_string(),
                ..Action::default()
            },
            source_metadata: None,
        });

        let now_later = first_slot + chrono::Duration::days(1);
        let n = ensure_active_occurrences_prepared(
            &mut charters,
            &mut store,
            &mut dirty,
            &[],
            now_later,
        )
        .unwrap();
        assert_eq!(n, 1, "no live token → the next slot is stamped");
        assert_eq!(charters[0].actions.len(), 3);
        let live_tokens: Vec<_> = charters[0]
            .actions
            .iter()
            .filter(|sa| {
                planned_start(sa.action.planned.as_ref()).is_some() && !is_resolved(sa.action.state)
            })
            .collect();
        assert_eq!(live_tokens.len(), 1, "exactly one live token at any time");
        assert!(
            planned_start(live_tokens[0].action.planned.as_ref()).unwrap() > first_slot,
            "advanced forward, not backward"
        );
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn occurrence_tokens_and_grafted_steps_are_excluded_from_standalone_sync() {
        // The materialized-token seal: an occurrence token (has a Plan link) and
        // its grafted template steps (its subtree) must never push as standalone
        // VTODOs — the master + deviations already represent the slot. An ordinary
        // dated action alongside them still syncs.
        let token = Uuid::now_v7();
        let step = Uuid::now_v7();
        let standalone = Uuid::now_v7();
        let plan_id = Uuid::now_v7();

        let model = DomainModel {
            objectives: vec![],
            charters: vec![crate::domain::Charter {
                actions: vec![
                    Action {
                        id: token,
                        name: "Weekly Review".into(),
                        planned: with_planned_start(None, Some(t(20))),
                        plan_id: Some(plan_id),
                        external_occurrence_key: Some("20260420T170000Z".into()),
                        ..Default::default()
                    },
                    Action {
                        id: step,
                        parent_id: Some(token),
                        name: "Review the inbox".into(),
                        ..Default::default()
                    },
                    Action {
                        id: standalone,
                        name: "buy milk".into(),
                        planned: with_planned_start(None, Some(t(21))),
                        ..Default::default()
                    },
                ],
                ..Default::default()
            }],
        };

        let store = PlansSyncStore::new(Path::new("/tmp/plans"));

        // Empty vdir: without the seal every action here would push as a new Plan.
        let report = plan_one_off_sync(&model, &store, &[]).unwrap();
        let pushed: HashSet<Uuid> = report.entries.iter().map(|e| e.action_id).collect();

        assert!(
            !pushed.contains(&token),
            "the occurrence token must not leak to the vdir"
        );
        assert!(
            !pushed.contains(&step),
            "the grafted step must stay local, not leak to the vdir"
        );
        assert!(
            pushed.contains(&standalone),
            "an ordinary dated action still reconciles"
        );
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn templated_plan_stamps_root_plus_grafted_steps() {
        // The templated lane: `template:` adds a step-forest beneath the same
        // synthesized occurrence root the atomic lane stamps. One root token
        // (carrying the occurrence identity + Plan link), with the template's own
        // roots grafted as its children.
        let (mut charters, plan_id, uid) = weekly_charter(t(5));
        charters[0].plans[0].plan.template_name = Some("weekly-review".into());
        let steps = crate::parse_actions(
            "[ ] Review the inbox #01970000-0000-7000-0000-000000000001\n\
             [ ] Reflect on the week #01970000-0000-7000-0000-000000000002\n",
        )
        .unwrap();
        let template = SyncPlanTemplate {
            plan_id,
            generated_ids: vec![Uuid::now_v7(), Uuid::now_v7()],
            steps,
        };

        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        let mut dirty = HashSet::new();
        let n = ensure_active_occurrences_prepared(
            &mut charters,
            &mut store,
            &mut dirty,
            &[template],
            t(20),
        )
        .unwrap();
        assert_eq!(n, 1, "one plan → one token stamped");

        // Root token: carries the occurrence identity + Plan link, is parentless.
        let acts = &charters[0].actions;
        assert_eq!(acts.len(), 3, "one synthesized root + two grafted steps");
        let root = acts
            .iter()
            .find(|sa| sa.action.plan_id == Some(plan_id))
            .expect("the stamped occurrence root");
        assert!(
            root.action.parent_id.is_none(),
            "the occurrence root is a root"
        );
        let slot = planned_start(root.action.planned.as_ref()).unwrap();
        let key = canonical_occurrence_key(slot);
        assert_eq!(
            root.action.id,
            crate::workspace::calendar::ics::occurrence_action_id(&uid, &key)
        );
        assert_eq!(
            occurrence_links([&root.action]).get(&root.action.id),
            Some(&(plan_id, key))
        );

        // The template's roots graft *beneath* the occurrence root.
        let steps: Vec<_> = acts
            .iter()
            .filter(|sa| sa.action.parent_id == Some(root.action.id))
            .collect();
        assert_eq!(steps.len(), 2, "both template steps grafted under the root");
        let names: HashSet<&str> = steps.iter().map(|sa| sa.action.name.as_str()).collect();
        assert!(names.contains("Review the inbox"));
        assert!(names.contains("Reflect on the week"));
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn atomic_plan_stamps_a_childless_root() {
        // The atomic lane is the templated lane minus the template: a plan with no
        // `template_name` stamps exactly the synthesized root, no children — and a
        // *named-but-missing* template must degrade to the same, never fail the sync.
        let (mut charters, plan_id, _uid) = weekly_charter(t(5));
        charters[0].plans[0].plan.template_name = Some("does-not-exist".into());

        let mut store = PlansSyncStore::new(Path::new("/tmp/plans"));
        let mut dirty = HashSet::new();
        let n =
            ensure_active_occurrences_prepared(&mut charters, &mut store, &mut dirty, &[], t(20))
                .unwrap();

        assert_eq!(n, 1, "a missing template still stamps the root token");
        assert_eq!(charters[0].actions.len(), 1, "no phantom children grafted");
        assert_eq!(charters[0].actions[0].action.plan_id, Some(plan_id));
    }
}
