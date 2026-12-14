//! A recurring event made in a calendar app becomes a Habit (platform
//! Decision 64). The Habit gets a new native UUID; the event's UID stays its
//! transport address in the sidecar (`ics_schedule_spec.md`). Its name,
//! description, block and rule become the Habit line, and its frame and
//! exceptions become sidecar facts, so the series merge then finds both sides
//! agreeing. Overrides wait as pending overrides, and `apply habits`
//! generates the arrived slots.

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};

use icalendar::{Calendar, CalendarComponent, Component};
use serde_json::{Value, json};
use uuid::Uuid;

use crate::domain::Action;
use crate::workspace::Workspace;
use crate::workspace::actions::{OutputFormat, SourceMetadata, format};
use crate::workspace::habit_files::habits_from_actions;
use crate::workspace::resource::{ExpectedResource, ResourceLocation};

use super::habit_fields::{SeriesBlock, SeriesExceptions};
use super::ics::plan_id_from_ics_uid;
use super::kind_change::{self, KindChange};
use super::sync_store::PlansSyncStore;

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
/// event lost its recurrence is left for the series merge to skip.
pub fn adopt_series(
    workspace: &mut Workspace,
    resources: &[PlanResourceState],
    sidecars: &mut BTreeMap<PathBuf, Value>,
    store: &PlansSyncStore,
    mut new_id: impl FnMut() -> Uuid,
) -> SeriesAdoption {
    let claimed: HashMap<String, Uuid> = workspace
        .charters
        .iter()
        .flat_map(|charter| {
            let metadata = sidecars.get(&charter.plans_dir);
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
                workspace, habit, location, &calendar, event,
            ));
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
                workspace, action, location, &calendar, event,
            ));
            found.held.push((location.clone(), plan_id));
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
        match adopt(&calendar, uid, new_id(), workspace, charter, resource) {
            Ok(adoption) => {
                let charter = &mut workspace.charters[charter];
                sidecars
                    .entry(charter.plans_dir.clone())
                    .or_insert_with(|| json!({}))
                    .as_object_mut()
                    .map(|habits| habits.insert(adoption.id.to_string(), adoption.facts.clone()));
                found.habits.push(adoption);
            }
            Err(error) => found.warnings.push(format!(
                "recurring event {uid} not taken in as a Habit at {}: {error}",
                resource.location
            )),
        }
    }
    found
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
        .position(|c| c.plans_dir == collection && c.actions_file.is_some())
}

fn adopt(
    calendar: &Calendar,
    uid: &str,
    id: Uuid,
    workspace: &mut Workspace,
    charter: usize,
    resource: &PlanResourceState,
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
    let block = SeriesBlock::peer(calendar, event)?;
    let exceptions = SeriesExceptions::peer(event)?;
    let root = Action {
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
    let line = format(&vec![root.clone()], OutputFormat::Actions, None, None)?;
    let habit = habits_from_actions(std::slice::from_ref(&root))
        .pop()
        .ok_or("no Habit")?;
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
            "frame": block.frame,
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
