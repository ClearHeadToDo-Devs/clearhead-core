//! Field-wise three-way reconciliation between Actions and the plans vdir.
//!
//! The plans vdir is the complete integration boundary. No server, account,
//! href, ETag, or transport-specific metadata enters this module. Each owned
//! VTODO field is merged independently against its last-agreed value so a
//! conflict in one field never blocks safe changes in another.

use crate::domain::time::{
    Planned, Precision, planned_end, planned_start, with_planned_end, with_planned_start,
};
use chrono::{DateTime, Local, Utc};
use icalendar::{Calendar, CalendarComponent, Component, Event, Todo, TodoStatus};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};
use uuid::Uuid;

use super::habit_series::{HabitSeriesEntry, HabitSeriesInput};
use super::habit_time::{define_iana_zone, prune_zones};
use super::ics::{
    ICSPlan, PlanActionProjection, action_to_vtodo_in, parse_ics, plan_id_from_ics_uid,
    scheduled_end, set_event_end, set_start, set_todo_end,
};
use super::sync_store::{
    CONTEXTS_FIELD, DESCRIPTION_FIELD, PRIORITY_FIELD, PlansSyncStore, SCHEDULED_AT_FIELD,
    SCHEDULED_END_FIELD, STATE_FIELD, TITLE_FIELD, UID_FIELD, serialize_plans_sync_store,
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
use crate::workspace::sidecar::{ActionPlanLink, CharterMetadata, render_sidecar};
use crate::workspace::store::{Workspace, WorkspaceError};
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

    /// Whether the calendar holds a block this merge has not settled in the
    /// Action's favour: it wins, or the two still conflict.
    fn calendar_keeps_block(&self) -> bool {
        [&self.scheduled_at, &self.scheduled_end]
            .into_iter()
            .any(|bound| {
                matches!(
                    bound,
                    Reconcile::TakeCalendar(_) | Reconcile::Conflict { .. }
                )
            })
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
    /// Kind changes proposed and deferred: nothing changed for them.
    pub kind_changes: Vec<super::kind_change::KindChange>,
    /// One-offs made recurring that became Habits (id and name).
    pub kind_converted: Vec<(Uuid, String)>,
    /// One-offs made recurring whose event was restored as a one-off.
    pub kind_reverted: Vec<(Uuid, String)>,
    /// Habits made one-off that ended: Habit id and name, and the one-off
    /// Action that took the event.
    pub kind_ended: Vec<(Uuid, String, Uuid)>,
    /// Habits made one-off whose event was restored as their series.
    pub kind_restored: Vec<(Uuid, String)>,
    /// Habits completed because their series was deleted on the calendar.
    pub habit_closures: Vec<(Uuid, String)>,
    /// Calendar resources that do not read cleanly, by path, with the reason.
    /// Sync leaves them as they are and reads no event as deleted meanwhile.
    pub held: Vec<(String, String)>,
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
            && self.kind_changes.is_empty()
            && self.kind_converted.is_empty()
            && self.kind_reverted.is_empty()
            && self.kind_ended.is_empty()
            && self.kind_restored.is_empty()
            && self.habit_closures.is_empty()
            && self.held.is_empty()
            && self.warnings.is_empty()
    }

    /// Whether `action`, linked to an observed one-off Plan, has no schedule
    /// and so has no Plan either (process.md, Plans). Ask after conflicts are
    /// resolved: while the calendar still holds a block the Action never
    /// agreed to drop, the Plan stays.
    pub fn unschedules(&self, action: &Action) -> bool {
        action.planned.is_none()
            && !self
                .entries
                .iter()
                .any(|entry| entry.action_id == action.id && entry.calendar_keeps_block())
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
            take_action: self.habit_exports.len()
                + self.kind_reverted.len()
                + self.kind_restored.len(),
            take_calendar: self.imports.len()
                + self.habit_adoptions.len()
                + self.kind_converted.len()
                + self.kind_ended.len()
                + self.habit_closures.len(),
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
    plan_one_off_sync_in(model, store, plans, None)
}

/// [`plan_one_off_sync`] on a sync host whose IANA zone is `host`: a one-off
/// whose block both sides agree on, but which the calendar holds in another
/// form than sync writes, is written again (platform Decision 77).
pub fn plan_one_off_sync_in(
    model: &DomainModel,
    store: &PlansSyncStore,
    plans: &[ICSPlan],
    host: Option<&str>,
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
        let (mut scheduled_at, mut scheduled_end) = reconcile_block(
            (
                planned_start(action.planned.as_ref()),
                planned_end(action.planned.as_ref()),
            ),
            (scheduled_bases.get(&action.id), end_bases.get(&action.id)),
            (resource.plan.dtstart, resource.schedule_end),
        );
        let agreed = |outcome: &Reconcile<Time>| {
            matches!(outcome, Reconcile::NoOp | Reconcile::Converged(_))
        };
        if agreed(&scheduled_at)
            && agreed(&scheduled_end)
            && !in_written_form(action.planned.as_ref(), resource, host)
        {
            scheduled_at = Reconcile::TakeAction(planned_start(action.planned.as_ref()));
            scheduled_end = Reconcile::TakeAction(planned_end(action.planned.as_ref()));
        }
        let entry = SyncEntry {
            action_id: action.id,
            uid,
            name: action.name.clone(),
            scheduled_at,
            scheduled_end,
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

/// Whether the calendar holds a one-off's block in the form sync writes for
/// its text: a date as a DATE, and a time without a zone in the host's zone,
/// or floating on a host whose zone has no IANA name (Decision 77), and one with
/// a zone in its text in that zone. A time with an offset keeps the frame it was written in.
fn in_written_form(action: Option<&Planned>, plan: &ICSPlan, host: Option<&str>) -> bool {
    let (Some(action), Some(calendar)) = (action, plan.planned.as_ref()) else {
        return true;
    };
    if action.start.precision == Precision::Day {
        return calendar.start.precision == Precision::Day;
    }
    // A time without an offset is written in the zone its text names, or in
    // the host's; each end in its own (Decision 81). Floating on a host with no
    // IANA zone.
    if action.start.offset.is_some() {
        return true;
    }
    let expected = |bound: crate::domain::time::Bound| -> Option<Option<&str>> {
        if bound.offset.is_some() || bound.precision == Precision::Day {
            return None;
        }
        Some(bound.zone.map(|zone| zone.name()).or(host))
    };
    let start_ok = expected(action.start).is_none_or(|zone| {
        plan.start_zone.as_deref() == zone && (zone.is_some() || calendar.start.offset.is_none())
    });
    let end_ok = match (action.end.and_then(expected), &plan.end_zone) {
        (Some(zone), Some(written)) => written.as_deref() == zone,
        _ => true,
    };
    start_ok && end_ok
}

/// Merge a planned block. Its start and end reconcile independently while both
/// sides have one. An Action without `@` has dropped the block as a whole, so
/// there the pair merges as one value: a change to either bound on the calendar
/// is a conflict over all of it.
fn reconcile_block(
    action: (Time, Time),
    base: (Option<&Time>, Option<&Time>),
    calendar: (Time, Time),
) -> (Reconcile<Time>, Reconcile<Time>) {
    if action.0.is_some() {
        return (
            reconcile(&action.0, base.0, Some(&calendar.0)),
            reconcile(&action.1, base.1, Some(&calendar.1)),
        );
    }
    let base = base.0.copied().zip(base.1.copied());
    match reconcile(&action, base.as_ref(), Some(&calendar)) {
        Reconcile::NoOp => (Reconcile::NoOp, Reconcile::NoOp),
        Reconcile::TakeAction((start, end)) => {
            (Reconcile::TakeAction(start), Reconcile::TakeAction(end))
        }
        Reconcile::TakeCalendar((start, end)) => {
            (Reconcile::TakeCalendar(start), Reconcile::TakeCalendar(end))
        }
        Reconcile::Converged((start, end)) => {
            (Reconcile::Converged(start), Reconcile::Converged(end))
        }
        Reconcile::Conflict { action, calendar } => (
            conflict_unless_equal(action.0, calendar.0),
            conflict_unless_equal(action.1, calendar.1),
        ),
    }
}

/// One bound of a conflicting block. A bound both sides already share has
/// nothing to ask, and records no base: the block as a whole is not agreed.
fn conflict_unless_equal(action: Time, calendar: Time) -> Reconcile<Time> {
    if action == calendar {
        Reconcile::NoOp
    } else {
        Reconcile::Conflict { action, calendar }
    }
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

/// The ids of every Habit occurrence **and its stamped subtree**.
///
/// An occurrence root is any action with native occurrence lineage; its
/// template steps are its descendants by `parent_id`. The Habit's series
/// resource represents them, so one-off reconciliation excludes them from
/// standalone creation. Returns an empty set when there are none.
fn occurrence_subtree_ids(model: &DomainModel) -> HashSet<Uuid> {
    let actions = model.all_actions();
    let roots: HashSet<_> = actions
        .iter()
        .filter(|action| action.native_occurrence.is_some())
        .map(|action| action.id)
        .collect();
    if roots.is_empty() {
        return HashSet::new();
    }
    let parent_of: HashMap<Uuid, Option<Uuid>> =
        actions.iter().map(|a| (a.id, a.parent_id)).collect();

    let mut owned = HashSet::new();
    for action in &actions {
        // Walk the parent chain; if it reaches an occurrence root the action is part of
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
    pub habit_writes: Vec<SyncCalendarWrite>,
    pub habit_series: HabitSeriesInput,
    /// Accepted kind changes: Actions that became Habits leave their file.
    pub kind_conversions: Vec<super::kind_change::KindConversion>,
    /// Reverted kind changes: events rewritten as their one-off.
    pub kind_reverts: Vec<SyncCalendarWrite>,
    pub codec_migrations: Vec<SyncCodecMigration>,
    pub observed_resources: Vec<ResourcePrecondition>,
    pub store_location: ResourceLocation,
    pub store_expected: ExpectedResource,
    /// The sync host's IANA zone: an unzoned one-off is written in it
    /// (Decision 77). `None` writes it floating.
    pub host_zone: Option<String>,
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
        habit_writes,
        habit_series,
        kind_conversions,
        kind_reverts,
        codec_migrations,
        observed_resources,
        store_location,
        store_expected,
        host_zone,
    } = input;
    let mut changes = apply_report(&mut workspace, &mut store, report)?;
    let mut dirty_sidecars = HashSet::new();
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
    for conversion in &kind_conversions {
        let resource = action_resources
            .iter_mut()
            .find(|resource| resource.actions_file == conversion.actions_file)
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "kind change sidecar evidence is missing for {}",
                    conversion.actions_file.display()
                ))
            })?;
        for id in &conversion.removed {
            resource.sidecar.actions.remove(&id.to_string());
            store.clear_action_bases(*id);
        }
        // As catch-up records a stamped occurrence.
        if let Some(occurrence) = &conversion.occurrence {
            resource
                .sidecar
                .actions
                .entry(occurrence.id.to_string())
                .or_default()
                .occurrence = occurrence
                .native_occurrence
                .clone()
                .map(crate::workspace::sidecar::OccurrenceLineage::Native);
            super::habit_series::stamp_occurrence_base(&mut store, occurrence)?;
        }
        dirty_sidecars.insert(conversion.actions_file.clone());
        changes
            .dirty_actions
            .insert(conversion.actions_file.clone());
        changes
            .dirty_actions
            .extend(conversion.retargeted.iter().cloned());
    }
    changes
        .dirty_actions
        .extend(habit_series.ended_actions_files().cloned());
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

    let mut rendered_mirrors = BTreeMap::<ResourceLocation, String>::new();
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
        let rendered = render_action_mirror(
            source,
            &mirror.uid,
            &mirror.action,
            &mirror.fields,
            resource.component_kind,
            host_zone.as_deref(),
        )?;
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
        if migration.component_kind == PlanComponentKind::VTodo
            && migration.plan.recurrence.is_none()
            && let Some((charter_idx, action_idx)) =
                workspace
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
            let uid = migration
                .plan
                .external_id
                .clone()
                .unwrap_or_else(|| migration.plan.id.to_string());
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
                host_zone.as_deref(),
            )?;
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
    effects.extend(
        habit_writes
            .into_iter()
            .chain(kind_reverts)
            .map(|write| Effect::Write {
                path: write.location,
                bytes: write.content.into_bytes(),
            }),
    );
    effects.extend(
        plan_unlinks
            .into_iter()
            .filter_map(|unlink| unlink.calendar_location.map(|path| Effect::Remove { path })),
    );

    store.undecided = report.undecided();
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

fn locate_import_charter(
    charters: &[MarkdownCharter],
    import: &SyncImport,
) -> Result<usize, WorkspaceError> {
    charters
        .iter()
        .position(|charter| charter.plans_dir.as_ref() == Some(&import.plans_dir))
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
            .and_then(|path| crate::workspace::actions_anchor_for_document(path))
            .unwrap_or_else(|| PathBuf::from(format!("{}.actions", import.charter_name)))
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
        planned: source.planned,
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
    host: Option<&str>,
) -> Result<String, WorkspaceError> {
    let mut calendar =
        render_mirror_components(content, uid, action, fields, component_kind, host)?;
    // The zones sync writes a time in: the host's, and any a time names in its text.
    if let Some(planned) = action.planned.as_ref() {
        let written = host.into_iter().chain(
            [Some(planned.start), planned.end]
                .into_iter()
                .flatten()
                .filter_map(|bound| bound.zone.map(|zone| zone.name())),
        );
        for zone in written {
            let used = calendar.components.iter().any(|component| {
                let bounds = match component {
                    CalendarComponent::Event(event) => event.properties(),
                    CalendarComponent::Todo(todo) => todo.properties(),
                    _ => return false,
                };
                ["DTSTART", "DTEND"].iter().any(|key| {
                    bounds
                        .get(*key)
                        .and_then(|bound| bound.params().get("TZID"))
                        .is_some_and(|tzid| tzid.value() == zone)
                })
            });
            if used {
                define_iana_zone(&mut calendar, zone, planned.start.local)
                    .map_err(WorkspaceError::Parse)?;
            }
        }
    }
    // A zone the host wrote before its zone changed names no time any more.
    prune_zones(&mut calendar);
    Ok(super::ics_write::write(calendar))
}

fn render_mirror_components(
    content: Option<&str>,
    uid: &str,
    action: &Action,
    fields: &[SyncField],
    component_kind: PlanComponentKind,
    host: Option<&str>,
) -> Result<Calendar, WorkspaceError> {
    let Some(content) = content else {
        let mut calendar = Calendar::new().name("ClearHead Actions").done();
        match component_kind {
            PlanComponentKind::VTodo => {
                let mut todo = action_to_vtodo_in(action, host);
                todo.uid(uid);
                calendar.push(todo);
            }
            PlanComponentKind::VEvent => {
                let mut event = Event::new();
                event.uid(uid).summary(&action.name);
                if let Some(description) = &action.description {
                    event.description(description);
                }
                set_start(&mut event, action.planned.as_ref(), host);
                set_event_end(&mut event, action.planned.as_ref(), host);
                calendar.push(event);
            }
        }
        return Ok(calendar);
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
                patch_todo(todo, action, fields, host);
                found = true;
                break;
            }
            (PlanComponentKind::VEvent, CalendarComponent::Event(event))
                if event.get_uid() == Some(uid)
                    && event.property_value("RECURRENCE-ID").is_none() =>
            {
                patch_event(event, action, fields, host);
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
    Ok(calendar)
}

fn patch_event(event: &mut Event, action: &Action, fields: &[SyncField], host: Option<&str>) {
    let fields: HashSet<_> = fields.iter().copied().collect();
    if fields.contains(&SyncField::ScheduledAt) {
        set_start(event, action.planned.as_ref(), host);
    }
    if fields.contains(&SyncField::ScheduledEnd) {
        set_event_end(event, action.planned.as_ref(), host);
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

fn patch_todo(todo: &mut Todo, action: &Action, fields: &[SyncField], host: Option<&str>) {
    let fields: HashSet<_> = fields.iter().copied().collect();
    // A VTODO's end is a DURATION from its start, so moving the start alone
    // rewrites it to keep the calendar's end where it was.
    let calendar_end = scheduled_end(todo);
    if fields.contains(&SyncField::ScheduledAt) {
        set_start(todo, action.planned.as_ref(), host);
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
        .map(SourcedAction::as_written)
        .collect::<Vec<_>>();
    format(&actions, OutputFormat::Actions, None, None).map_err(WorkspaceError::Actions)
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
            habit_writes: vec![],
            habit_series: HabitSeriesInput::default(),
            kind_conversions: Vec::new(),
            kind_reverts: Vec::new(),
            codec_migrations: vec![],
            observed_resources: vec![],
            store_location,
            store_expected: ExpectedResource::Missing,
            host_zone: None,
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
            crate::workspace::sidecar::ActionMeta {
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
            habit_writes: vec![],
            habit_series: HabitSeriesInput::default(),
            kind_conversions: Vec::new(),
            kind_reverts: Vec::new(),
            codec_migrations: vec![],
            observed_resources: vec![],
            store_location: store_location.clone(),
            store_expected: ExpectedResource::Revision(crate::workspace::ResourceRevision::new(
                "store-revision",
            )),
            host_zone: None,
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
            None,
        )
        .unwrap();
        assert!(output.contains("SUMMARY:New\r\n"));
        assert!(output.contains("DESCRIPTION:New description"));
        assert!(!output.contains("Old"));
        assert!(output.contains("X-VENDOR-KEEP:yes"));
    }

    fn habit_occurrence(id: Uuid, planned: Option<DateTime<Local>>) -> Action {
        Action {
            id,
            name: "Weekly Review".into(),
            planned: with_planned_start(None, planned),
            native_occurrence: Some(crate::domain::NativeOccurrence {
                habit_id: Uuid::now_v7(),
                occurrence_key: "U:2026-04-20T17:00:00Z".into(),
                plan_title: "Weekly Review".into(),
                plan_uid: None,
                scheduled_at: None,
                rrule: None,
                template: None,
                extra: Default::default(),
            }),
            ..Default::default()
        }
    }

    #[test]
    fn one_off_planner_excludes_recurring_plans_and_habit_occurrences() {
        let recurring = parse_ics(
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
                std::slice::from_ref(&recurring),
            )
            .unwrap()
            .entries
            .is_empty()
        );

        // A scheduled Habit occurrence has no Plan link, yet never pushes as a
        // new one-off: its series resource represents it.
        let occurrence = habit_occurrence(Uuid::now_v7(), recurring.plan.dtstart);
        assert!(
            plan_one_off_sync(
                &model_with(occurrence),
                &PlansSyncStore::new(Path::new("/tmp/plans")),
                &[],
            )
            .unwrap()
            .entries
            .is_empty()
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
        patch_todo(todo, &action, &[SyncField::Title], None);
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
            None,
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
            planned: with_planned_end(with_planned_start(None, Some(t(20))), Some(t(25))),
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
                planned: source.planned,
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
                    planned: None,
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

    #[cfg(feature = "formatting")]
    #[test]
    fn habit_occurrences_and_their_steps_are_excluded_from_standalone_sync() {
        // A Habit occurrence and its stamped template steps (its subtree) must
        // never push as standalone one-offs: the Habit's series resource
        // represents the slot. An ordinary dated action alongside them still syncs.
        let token = Uuid::now_v7();
        let step = Uuid::now_v7();
        let standalone = Uuid::now_v7();

        let model = DomainModel {
            objectives: vec![],
            charters: vec![crate::domain::Charter {
                actions: vec![
                    habit_occurrence(token, Some(t(20))),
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
            "the Habit occurrence must not leak to the vdir"
        );
        assert!(
            !pushed.contains(&step),
            "its step must stay local, not leak to the vdir"
        );
        assert!(
            pushed.contains(&standalone),
            "an ordinary dated action still reconciles"
        );
    }
}
