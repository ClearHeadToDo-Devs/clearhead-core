//! A recurring event made in a calendar app becomes a Habit (platform
//! Decision 64). The Habit gets a new native UUID; the event's UID stays its
//! transport address in the sidecar (`ics_schedule_spec.md`). Its name,
//! description, block and rule become the Habit line, and its frame and
//! exceptions become sidecar facts, so the series merge then finds both sides
//! agreeing. Overrides wait as pending overrides, and `apply habits`
//! generates the arrived slots.

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};

use chrono::{DateTime, Local};
use icalendar::{Calendar, CalendarComponent, Component};
use serde_json::{Value, json};
use uuid::Uuid;

use crate::domain::habit_slots::{NativeSlot, occurrence_id};
use crate::domain::time::Bound;
use crate::domain::{Action, collect_subtree_ids};
use crate::workspace::actions::{
    OutputFormat, ParseMode, ParsedDocument, SourceMetadata, SourcedAction, format,
    parse_actions_with_mode,
};
use crate::workspace::habit_files::habits_from_actions;
use crate::workspace::habit_stamp::{StampSource, stamp_occurrence};
use crate::workspace::predecessors::PredecessorScope;
use crate::workspace::resource::{ExpectedResource, ResourceLocation};
use crate::workspace::{Workspace, WorkspaceError};

use super::habit_fields::{SeriesBlock, SeriesExceptions};
use super::habit_occurrences::{overlay, series_in_host_zone, slot_key};
use super::ics::plan_id_from_ics_uid;
use super::kind_change::{self, HabitEnding, KindAnswer, KindAnswers, KindChange, KindConversion};
use super::reconcile::SyncCalendarWrite;
use super::sync_store::PlansSyncStore;

/// The host's read of a named template for a Habit in `habits_file`
/// (relative to the charters directory): its path and parsed text, or None
/// when no template has that name.
pub type TemplateLookup<'a> =
    &'a dyn Fn(&Path, &str) -> Result<Option<(PathBuf, ParsedDocument)>, String>;

/// A calendar resource the host read, handed to pure calendar preparation.
#[derive(Clone, Debug)]
pub struct PlanResourceState {
    pub location: ResourceLocation,
    pub source: String,
    pub expected: ExpectedResource,
}

/// What adoption found among the calendar resources.
#[derive(Debug, Default)]
pub struct SeriesAdoption {
    pub habits: Vec<HabitAdoption>,
    /// Recurring resources sync must leave untouched, with the Plan id their
    /// UID derives: a recurring VTODO, or a one-off made recurring.
    pub held: Vec<(ResourceLocation, Uuid)>,
    /// Events whose kind changed, proposed and left as they are.
    pub kind_changes: Vec<KindChange>,
    /// Accepted one-offs made recurring: their Habits are in `habits`.
    pub conversions: Vec<KindConversion>,
    pub converted: Vec<(Uuid, String)>,
    /// Reverted kind changes: the event rewritten as the one-off, or as the
    /// Habit's series.
    pub reverts: Vec<SyncCalendarWrite>,
    pub reverted: Vec<(Uuid, String)>,
    /// Accepted Habits made one-off: what each ending changed.
    pub endings: Vec<HabitEnding>,
    /// Reverted Habits made one-off (id and name).
    pub restored: Vec<(Uuid, String)>,
    pub warnings: Vec<String>,
}

/// One recurring event taken in as a new Habit.
#[derive(Debug, Clone)]
pub struct HabitAdoption {
    pub id: Uuid,
    pub name: String,
    /// The charter's habits file, relative to the charters directory.
    pub habits_file: PathBuf,
    pub(super) line: String,
    pub(super) facts: Value,
}

/// The sidecar UID a Habit's calendar resource carries.
pub(super) fn habit_uid(id: Uuid, metadata: Option<&Value>) -> String {
    metadata
        .and_then(|m| m.get(id.to_string()))
        .and_then(|m| m.get("uid"))
        .and_then(Value::as_str)
        .map_or_else(|| id.to_string(), str::to_owned)
}

/// Adopt every recurring event that no Habit claims, under an id from
/// `new_id`, adding each Habit to `workspace` and its facts to `sidecars`
/// (keyed by collection, as `plan_habit_exports` reads them). A series the
/// sync store already knows is left alone.
///
/// A recurring VTODO is held, with a warning, for sync to leave untouched
/// (not part of this calendar integration, `workspace.md`). A kind change is
/// proposed, never silently applied (`process.md`): a one-off a linked Action
/// still owns that became recurring on the calendar is held, and a Habit whose
/// event lost its recurrence is left for the series merge to skip. `answers`
/// accept or revert the kind changes they name; `now` dates a Habit an
/// accepted answer ends, and `templates` reads the named template of a
/// Habit an accepted answer makes.
#[allow(clippy::too_many_arguments)]
pub fn adopt_series(
    workspace: &mut Workspace,
    resources: &[PlanResourceState],
    sidecars: &mut BTreeMap<PathBuf, Value>,
    store: &PlansSyncStore,
    answers: &KindAnswers,
    now: DateTime<Local>,
    host_zone: Option<&str>,
    mut new_id: impl FnMut() -> Uuid,
    templates: TemplateLookup<'_>,
) -> Result<SeriesAdoption, WorkspaceError> {
    let claimed: HashMap<String, Uuid> = workspace
        .charters
        .iter()
        .flat_map(|charter| {
            let metadata = charter.plans_dir.as_ref().and_then(|dir| sidecars.get(dir));
            charter.habits.iter().map(move |habit| {
                (
                    habit_uid(habit.definition.id, metadata),
                    habit.definition.id,
                )
            })
        })
        .collect();
    let one_offs: HashMap<Uuid, Uuid> = workspace
        .charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .filter(|a| a.action.external_occurrence_key.is_none())
        .filter_map(|a| Some((a.action.plan_id?, a.action.id)))
        .collect();
    let mut found = SeriesAdoption::default();
    let mut made_recurring = Vec::new();
    let mut made_one_off = Vec::new();
    for resource in resources {
        let Ok(calendar) = resource.source.parse::<Calendar>() else {
            continue;
        };
        let location = &resource.location;
        if let Some(event) = single_master(&calendar)
            && let Some(habit) = event
                .get_uid()
                .and_then(|uid| claimed.get(uid))
                .and_then(|id| find_habit(workspace, *id))
            && !habit.definition.state.is_terminal()
        {
            found.kind_changes.push(kind_change::habit_made_one_off(
                workspace, habit, location, &calendar, event, host_zone,
            ));
            made_one_off.push((resource, habit.definition.id));
            continue;
        }
        let Some((uid, event)) = recurring_master(&calendar) else {
            continue;
        };
        if claimed.contains_key(uid) {
            continue;
        }
        let plan_id = plan_id_from_ics_uid(uid);
        if let Some(action) = one_offs
            .get(&plan_id)
            .and_then(|id| find_action(workspace, *id))
            && let Some(event) = event
        {
            found.kind_changes.push(kind_change::one_off_made_recurring(
                workspace, action, location, &calendar, event, host_zone,
            ));
            found.held.push((location.clone(), plan_id));
            made_recurring.push((resource, action.id, plan_id));
            continue;
        }
        if event.is_none() {
            found.held.push((location.clone(), plan_id));
            found.warnings.push(format!(
                "recurring task {uid} at {location} left alone: only recurring events sync, as Habits"
            ));
            continue;
        }
        // The store has merge bases under a native UID only for a series
        // synced before, such as a Habit since deleted here: taking it in
        // again would resurrect it.
        if Uuid::parse_str(uid).is_ok_and(|id| store.actions.contains_key(&id)) {
            continue;
        }
        let Some(charter) = owner(workspace, &resource.location.path.to_string()) else {
            continue;
        };
        match adopt(
            &calendar,
            uid,
            new_id(),
            workspace,
            charter,
            resource,
            &[],
            host_zone,
        ) {
            Ok(adoption) => {
                record_facts(sidecars, workspace, charter, &adoption);
                found.habits.push(adoption);
            }
            Err(error) => found.warnings.push(format!(
                "recurring event {uid} not taken in as a Habit at {}: {error}",
                resource.location
            )),
        }
    }
    let answers = answers
        .resolve(&found.kind_changes)
        .map_err(WorkspaceError::Actions)?;
    for (resource, id, plan_id) in made_recurring {
        let Some(answer) = answers.get(&id) else {
            continue;
        };
        let name = find_action(workspace, id).map_or_else(String::new, |a| a.name.clone());
        let failed = |error: String| {
            WorkspaceError::Actions(format!(
                "cannot answer the kind change of {name} #{id}: {error}"
            ))
        };
        match answer {
            KindAnswer::Accept => {
                let (charter, adoption, conversion) =
                    convert(workspace, resource, id, templates, host_zone).map_err(failed)?;
                record_facts(sidecars, workspace, charter, &adoption);
                found.habits.push(adoption);
                found.conversions.push(conversion);
                found.converted.push((id, name));
                found.held.retain(|(_, held)| *held != plan_id);
            }
            KindAnswer::Revert => {
                let calendar: Calendar = resource.source.parse().map_err(failed)?;
                let (uid, _) =
                    recurring_master(&calendar).ok_or_else(|| failed("no series".into()))?;
                let action =
                    find_action(workspace, id).ok_or_else(|| failed("no Action".into()))?;
                found.reverts.push(SyncCalendarWrite {
                    location: resource.location.clone(),
                    content: kind_change::revert_to_one_off(
                        &resource.source,
                        uid,
                        action,
                        host_zone,
                    )
                    .map_err(failed)?,
                });
                found.reverted.push((id, name));
            }
        }
        found.kind_changes.retain(|change| change.id != id);
    }
    for (resource, id) in made_one_off {
        let Some(answer) = answers.get(&id) else {
            continue;
        };
        let name =
            find_habit(workspace, id).map_or_else(String::new, |h| h.definition.name.clone());
        let failed = |error: String| {
            WorkspaceError::Actions(format!(
                "cannot answer the kind change of {name} #{id}: {error}"
            ))
        };
        let calendar: Calendar = resource.source.parse().map_err(failed)?;
        match answer {
            KindAnswer::Accept => {
                let ending =
                    kind_change::end_habit(workspace, &calendar, id, Bound::minute(now), host_zone)
                        .map_err(failed)?;
                found.endings.push(ending);
            }
            KindAnswer::Revert => {
                let charter = workspace
                    .charters
                    .iter()
                    .find(|c| c.habits.iter().any(|h| h.definition.id == id))
                    .ok_or_else(|| failed("no Habit".into()))?;
                let habit = find_habit(workspace, id).ok_or_else(|| failed("no Habit".into()))?;
                found.reverts.push(SyncCalendarWrite {
                    location: resource.location.clone(),
                    content: kind_change::revert_to_habit(
                        &resource.source,
                        habit,
                        charter.plans_dir.as_ref().and_then(|dir| sidecars.get(dir)),
                        now.to_utc(),
                        host_zone,
                    )
                    .map_err(failed)?,
                });
                found.restored.push((id, name));
            }
        }
        found.kind_changes.retain(|change| change.id != id);
    }
    Ok(found)
}

fn record_facts(
    sidecars: &mut BTreeMap<PathBuf, Value>,
    workspace: &Workspace,
    charter: usize,
    adoption: &HabitAdoption,
) {
    // Adoption reads a resource from the charter's own collection, so it has one.
    let Some(collection) = workspace.charters[charter].plans_dir.clone() else {
        return;
    };
    sidecars
        .entry(collection)
        .or_insert_with(|| json!({}))
        .as_object_mut()
        .map(|habits| habits.insert(adoption.id.to_string(), adoption.facts.clone()));
}

/// Accept a one-off made recurring as a text kind change does (`process.md`):
/// its line and subtree become the Habit and its template, keeping the
/// Action's UUID, and leave the actions file. The Habit's first occurrence
/// takes their place at once, even before its slot arrives, and Actions that
/// waited on the one-off wait on it: waiting on a Habit waits for the whole
/// series to end (`linting.md`, E009). Later slots stay with `apply habits`.
fn convert(
    workspace: &mut Workspace,
    resource: &PlanResourceState,
    id: Uuid,
    templates: TemplateLookup<'_>,
    host_zone: Option<&str>,
) -> Result<(usize, HabitAdoption, KindConversion), String> {
    let calendar: Calendar = resource.source.parse()?;
    let (uid, _) = recurring_master(&calendar).ok_or("no series")?;
    let charter = workspace
        .charters
        .iter()
        .position(|c| c.actions.iter().any(|a| a.action.id == id))
        .ok_or("no Action")?;
    let actions: Vec<Action> = workspace.charters[charter]
        .actions
        .iter()
        .map(|a| a.action.clone())
        .collect();
    let removed = collect_subtree_ids(&actions, id);
    let tree: Vec<Action> = actions
        .into_iter()
        .filter(|a| removed.contains(&a.id))
        .collect();
    if let Some(child) = tree.iter().find(|a| a.id != id && a.plan_id.is_some()) {
        return Err(format!(
            "its child {} #{} has its own calendar event; unschedule it first",
            child.name, child.id
        ));
    }
    let actions_file = workspace.charters[charter]
        .actions_file
        .clone()
        .ok_or("no actions file")?;
    let adoption = adopt(
        &calendar, uid, id, workspace, charter, resource, &tree, host_zone,
    )?;
    let habit = workspace.charters[charter]
        .habits
        .last()
        .ok_or("no Habit")?;
    let slot = kind_change::first_slot(habit, &adoption.facts)?;
    let first = occurrence_id(id, &slot.key);
    let position = workspace.charters[charter]
        .actions
        .iter()
        .position(|a| a.action.id == id)
        .ok_or("no Action")?;
    workspace.charters[charter]
        .actions
        .retain(|a| !removed.contains(&a.action.id));
    let occurrence = stamp_first(
        workspace, charter, &adoption, &slot, &calendar, templates, host_zone,
    )?;
    if let Some(tree) = &occurrence {
        let actions = &mut workspace.charters[charter].actions;
        let position = position.min(actions.len());
        actions.splice(
            position..position,
            tree.iter().cloned().map(|action| SourcedAction {
                action,
                source_metadata: None,
            }),
        );
    }
    let mut retargeted = Vec::new();
    for charter in &mut workspace.charters {
        let mut touched = false;
        for predecessor in charter
            .actions
            .iter_mut()
            .flat_map(|a| a.action.predecessors.iter_mut().flatten())
            .filter(|p| p.resolved_uuid == Some(id))
        {
            predecessor.raw_ref = format!("#{first}");
            predecessor.resolved_uuid = Some(first);
            touched = true;
        }
        if touched && let Some(file) = &charter.actions_file {
            retargeted.push(file.clone());
        }
    }
    Ok((
        charter,
        adoption,
        KindConversion {
            actions_file,
            removed,
            retargeted,
            occurrence: occurrence.and_then(|tree| tree.into_iter().next()),
        },
    ))
}

/// The new Habit's occurrence at `slot`, stamped as catch-up stamps it: from
/// its template, with the calendar's edit for that slot when it has one. None
/// when the Habit is closed or the occurrence already exists.
fn stamp_first(
    workspace: &Workspace,
    charter: usize,
    adoption: &HabitAdoption,
    slot: &NativeSlot,
    calendar: &Calendar,
    templates: TemplateLookup<'_>,
    host_zone: Option<&str>,
) -> Result<Option<Vec<Action>>, String> {
    if find_action(workspace, occurrence_id(adoption.id, &slot.key)).is_some() {
        return Ok(None);
    }
    let doc = parse_actions_with_mode(&adoption.line, ParseMode::Strict)
        .map_err(|e| e.to_string())?
        .document;
    let habit = habits_from_actions(&doc.actions).pop().ok_or("no Habit")?;
    let template = match habit.template.as_deref() {
        Some(name) if habit.children.is_empty() => templates(&adoption.habits_file, name)?,
        _ => None,
    };
    let scope = PredecessorScope::new(&workspace.charters);
    let Some(stamped) = stamp_occurrence(
        StampSource::new(&adoption.habits_file, &doc),
        adoption.id,
        template
            .as_ref()
            .map(|(path, doc)| StampSource::new(path, doc)),
        slot,
        &scope,
        Some(workspace.charters[charter].id),
    )
    .map_err(|e| e.to_string())?
    else {
        return Ok(None);
    };
    let mut tree = stamped.actions().to_vec();
    // As `take_pending_override` applies it; an unreadable edit is held.
    if let Some(edit) = calendar
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .find(|e| {
            e.property_value("RECURRENCE-ID").is_some()
                && slot_key(
                    calendar,
                    e,
                    series_in_host_zone(calendar, e.get_uid(), host_zone),
                )
                .is_ok_and(|key| key == slot.key)
        })
    {
        let mut edited = tree[0].clone();
        if overlay(
            calendar,
            edit,
            &mut edited,
            series_in_host_zone(calendar, edit.get_uid(), host_zone),
        )
        .is_ok()
        {
            tree[0] = edited;
        }
    }
    Ok(Some(tree))
}

/// The UID of a resource's recurring master, and the master when it is a
/// VEVENT (otherwise a VTODO).
fn recurring_master(calendar: &Calendar) -> Option<(&str, Option<&icalendar::Event>)> {
    calendar
        .components
        .iter()
        .find_map(|component| match component {
            CalendarComponent::Event(e) if recurring(e) => Some((e.get_uid()?, Some(e))),
            CalendarComponent::Todo(t) if recurring(t) => Some((t.get_uid()?, None)),
            _ => None,
        })
}

fn find_habit(workspace: &Workspace, id: Uuid) -> Option<&crate::domain::Habit> {
    workspace
        .charters
        .iter()
        .flat_map(|charter| &charter.habits)
        .find(|habit| habit.definition.id == id)
}

fn find_action(workspace: &Workspace, id: Uuid) -> Option<&Action> {
    workspace
        .charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .map(|a| &a.action)
        .find(|action| action.id == id)
}

/// A resource's single (non-recurring) event master.
fn single_master(calendar: &Calendar) -> Option<&icalendar::Event> {
    calendar
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .find(|e| {
            e.property_value("RECURRENCE-ID").is_none() && e.property_value("RRULE").is_none()
        })
}

fn recurring(master: &impl Component) -> bool {
    master.property_value("RECURRENCE-ID").is_none() && master.property_value("RRULE").is_some()
}

/// The charter owning `plans/<collection>/<resource>.ics`.
fn owner(workspace: &Workspace, path: &str) -> Option<usize> {
    let collection = Path::new(path.strip_prefix("plans/")?).parent()?;
    workspace
        .charters
        .iter()
        .position(|c| c.plans_dir.as_deref() == Some(collection) && c.actions_file.is_some())
}

/// `local` is the tree a conversion moves (empty for a new event): the root
/// keeps its local-only fields and its descendants become the template.
#[allow(clippy::too_many_arguments)]
fn adopt(
    calendar: &Calendar,
    uid: &str,
    id: Uuid,
    workspace: &mut Workspace,
    charter: usize,
    resource: &PlanResourceState,
    local: &[Action],
    host_zone: Option<&str>,
) -> Result<HabitAdoption, String> {
    super::ics::validate_plan_component_identities(
        calendar,
        Path::new(resource.location.path.as_str()),
    )
    .map_err(|e| e.to_string())?;
    let event = calendar
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .find(|e| e.property_value("RECURRENCE-ID").is_none())
        .ok_or("no series master")?;
    let name = event.get_summary().ok_or("missing SUMMARY")?;
    if name.trim().is_empty() || name.trim() != name || name.contains(['\r', '\n']) {
        return Err("SUMMARY is not a single Habit name".into());
    }
    let block = SeriesBlock::peer(calendar, event, host_zone)?;
    let exceptions = SeriesExceptions::peer(event)?;
    let mut root = Action {
        id,
        name: name.to_owned(),
        description: event.get_description().map(str::to_owned),
        planned: Some(block.planned),
        recurrence_rule: Some(
            event
                .property_value("RRULE")
                .unwrap_or_default()
                .trim()
                .to_owned(),
        ),
        ..Default::default()
    };
    if let Some(action) = local.iter().find(|a| a.id == id) {
        // A text move keeps the line's local-only fields (`process.md`).
        root = Action {
            name: root.name,
            description: root.description,
            planned: root.planned,
            recurrence_rule: root.recurrence_rule,
            plan_id: None,
            parent_id: None,
            external_occurrence_key: None,
            native_occurrence: None,
            charter: None,
            ..action.clone()
        };
    }
    // The charter hint is hydrated on load, not written by the user.
    let lines: Vec<Action> = std::iter::once(root.clone())
        .chain(local.iter().filter(|a| a.id != id).map(|a| Action {
            charter: None,
            ..a.clone()
        }))
        .collect();
    let line = format(&lines, OutputFormat::Actions, None, None)?;
    let habit = habits_from_actions(&lines).pop().ok_or("no Habit")?;
    habit.validate()?;
    let charter = &mut workspace.charters[charter];
    let anchor = charter
        .actions_file
        .clone()
        .ok_or("charter has no actions file")?;
    let habits_file = charter
        .habits_file
        .get_or_insert_with(|| habits_path(&anchor))
        .clone();
    charter
        .habit_sources
        .insert(root.id, SourceMetadata::default());
    charter.habits.push(habit);
    Ok(HabitAdoption {
        id: root.id,
        name: name.to_owned(),
        habits_file,
        line,
        facts: json!({
            "uid": uid,
            "frame": block.habit_frame(),
            "exdate": exceptions.exdate,
            "rdate": exceptions.rdate,
        }),
    })
}

/// `<stem>.habits.actions` beside `<stem>.actions`, the inverse of
/// `actions_anchor`.
fn habits_path(anchor: &Path) -> PathBuf {
    let stem = anchor
        .file_name()
        .and_then(|n| n.to_str())
        .and_then(|n| n.strip_suffix(".actions"))
        .unwrap_or("next");
    anchor.with_file_name(format!("{stem}.habits.actions"))
}

/// Append adopted Habit lines to a habits file's text.
pub(super) fn append_lines(source: &str, adoptions: &[&HabitAdoption]) -> String {
    let mut text = source.to_owned();
    if !text.is_empty() && !text.ends_with('\n') {
        text.push('\n');
    }
    for adoption in adoptions {
        text.push_str(adoption.line.trim_end());
        text.push('\n');
    }
    text
}
