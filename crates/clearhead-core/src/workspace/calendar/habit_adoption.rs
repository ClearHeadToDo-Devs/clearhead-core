//! A recurring event made in a calendar app becomes a Habit (platform
//! Decision 64). The Habit gets a new native UUID; the event's UID stays its
//! transport address in the sidecar (`ics_schedule_spec.md`). Its name,
//! description, block and rule become the Habit line, and its frame and
//! exceptions become sidecar facts, so the series merge then finds both sides
//! agreeing. Overrides wait as pending overrides, and `apply habits`
//! generates the arrived slots.

use std::collections::{BTreeMap, HashSet};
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
use super::sync_store::PlansSyncStore;

/// A calendar resource the host read, handed to pure calendar preparation.
#[derive(Clone, Debug)]
pub struct PlanResourceState {
    pub location: ResourceLocation,
    pub source: String,
    pub expected: ExpectedResource,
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

/// Adopt every recurring event that no Habit claims and that has no sync
/// history, under an id from `new_id`, adding each Habit to `workspace` and its facts to `sidecars`
/// (keyed by collection, as `plan_habit_exports` reads them). An event with
/// history is left alone: an Action already links to it or the store has
/// merge bases for it, so taking it in again could duplicate or resurrect work.
pub fn adopt_series(
    workspace: &mut Workspace,
    resources: &[PlanResourceState],
    sidecars: &mut BTreeMap<PathBuf, Value>,
    store: &PlansSyncStore,
    mut new_id: impl FnMut() -> Uuid,
) -> (Vec<HabitAdoption>, Vec<String>) {
    let claimed: HashSet<String> = workspace
        .charters
        .iter()
        .flat_map(|charter| {
            let metadata = sidecars.get(&charter.plans_dir);
            charter
                .habits
                .iter()
                .map(move |habit| habit_uid(habit.definition.id, metadata))
        })
        .collect();
    let history: HashSet<Uuid> = workspace
        .charters
        .iter()
        .flat_map(|charter| charter.actions.iter().filter_map(|a| a.action.plan_id))
        .chain(store.actions.keys().copied())
        .collect();
    let mut adoptions = Vec::new();
    let mut warnings = Vec::new();
    for resource in resources {
        let Ok(calendar) = resource.source.parse::<Calendar>() else {
            continue;
        };
        let Some(uid) = recurring_uid(&calendar) else {
            continue;
        };
        if claimed.contains(uid)
            || history.contains(&plan_id_from_ics_uid(uid))
            || Uuid::parse_str(uid).is_ok_and(|id| history.contains(&id))
        {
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
                adoptions.push(adoption);
            }
            Err(error) => warnings.push(format!(
                "recurring event {uid} not taken in as a Habit at {}: {error}",
                resource.location
            )),
        }
    }
    (adoptions, warnings)
}

/// The UID of a resource's recurring VEVENT master, if it has one.
fn recurring_uid(calendar: &Calendar) -> Option<&str> {
    calendar
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .find(|e| e.property_value("RECURRENCE-ID").is_none())
        .filter(|e| e.property_value("RRULE").is_some())
        .and_then(|e| e.get_uid())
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
