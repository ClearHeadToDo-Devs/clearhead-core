//! Create native Habit masters without routing them through legacy Plan stamping.

use std::collections::{BTreeMap, HashSet};
use std::path::{Path, PathBuf};

use chrono::{DateTime, Utc};
use icalendar::{Calendar, CalendarComponent, Component, Event, Property};
use uuid::Uuid;

use crate::domain::Habit;
use crate::domain::time::{Bound, Precision};
use crate::workspace::habit_stamp::text_exclusions;
use crate::workspace::resource::{ResourceLocation, WorkspacePath};
use crate::workspace::{Workspace, WorkspaceError};

use super::habit_series::HabitSeriesInput;
use super::habit_time::{fixed_timezone, fixed_tzid, read_bound};
use super::reconcile::{PlanResourceState, SyncCalendarWrite};

#[derive(Default)]
pub struct HabitExports {
    pub creations: Vec<(Uuid, SyncCalendarWrite)>,
    pub existing: HashSet<ResourceLocation>,
    pub series: HabitSeriesInput,
    pub warnings: Vec<String>,
}

/// Plan first publication and identify existing native series. Matching
/// resources are kept out of legacy sync and occurrence stamping.
pub fn plan_habit_exports(
    workspace: &Workspace,
    resources: &[PlanResourceState],
    sidecars: &BTreeMap<PathBuf, serde_json::Value>,
    now: DateTime<Utc>,
) -> Result<HabitExports, WorkspaceError> {
    let mut exports = HabitExports::default();
    let mut habits = BTreeMap::new();
    for charter in &workspace.charters {
        for habit in &charter.habits {
            let id = habit.definition.id;
            if !charter
                .habit_sources
                .get(&id)
                .is_some_and(|s| !s.is_id_generated)
            {
                exports.warnings.push(format!(
                    "Habit '{}' needs a written UUID before calendar export",
                    habit.definition.name
                ));
                continue;
            }
            let metadata = sidecars.get(&charter.plans_dir);
            let default_uid = id.to_string();
            let uid = metadata
                .and_then(|m| m.get(&default_uid))
                .and_then(|m| m.get("uid"))
                .and_then(|value| value.as_str())
                .unwrap_or(&default_uid)
                .to_owned();
            if habits
                .insert(uid.clone(), (charter, habit, metadata))
                .is_some()
            {
                return Err(WorkspaceError::Parse(format!(
                    "multiple Habits claim calendar UID {uid}"
                )));
            }
        }
    }
    if habits.is_empty() {
        return Ok(exports);
    }

    let mut observed = HashSet::new();
    for resource in resources {
        let calendar: Calendar = resource.source.parse().map_err(WorkspaceError::Parse)?;
        let mut components = calendar
            .components
            .iter()
            .filter_map(|component| match component {
                CalendarComponent::Event(event) => Some(component_address(event)),
                CalendarComponent::Todo(todo) => Some(component_address(todo)),
                _ => None,
            });
        let Some(uid) = components.clone().find_map(|(uid, is_override)| {
            uid.filter(|uid| !is_override && habits.contains_key(*uid))
        }) else {
            continue;
        };
        super::ics::validate_plan_component_identities(
            &calendar,
            Path::new(resource.location.path.as_str()),
        )?;
        if !observed.insert(uid.to_owned())
            || components.any(|(component_uid, _)| component_uid != Some(uid))
        {
            return Err(WorkspaceError::Parse(format!(
                "Habit UID {uid} does not have a unique calendar resource: {}",
                resource.location
            )));
        }
        exports.existing.insert(resource.location.clone());
        if let Some(error) = calendar
            .components
            .iter()
            .filter_map(CalendarComponent::as_event)
            .flat_map(|event| {
                ["DTSTART", "DTEND", "RECURRENCE-ID"]
                    .into_iter()
                    .filter_map(|key| event.properties().get(key))
            })
            .find_map(|property| read_bound(&calendar, property).err())
        {
            exports.warnings.push(format!(
                "Habit UID {uid} held at {}: {error}",
                resource.location
            ));
            continue;
        }
        let (charter, habit, _) = habits[uid];
        if !habit.definition.state.is_terminal()
            && let Some(path) = &charter.habits_file
            && let Some(event) = calendar
                .components
                .iter()
                .filter_map(CalendarComponent::as_event)
                .find(|event| event.property_value("RECURRENCE-ID").is_none())
            && let Err(error) = exports.series.observe(habit, path, resource, event)
        {
            exports.warnings.push(format!(
                "Habit UID {uid} held at {}: {error}",
                resource.location
            ));
        }
    }

    for (uid, (charter, habit, metadata)) in habits {
        let id = habit.definition.id;
        if observed.contains(&uid) || habit.definition.state.is_terminal() {
            continue;
        }
        let content = if uid != id.to_string() {
            Err("recreating a previously linked calendar resource is not supported yet".into())
        } else {
            render_habit_master(habit, metadata, now)
        };
        let content = match content {
            Ok(content) => content,
            Err(error) => {
                exports.warnings.push(format!(
                    "Habit '{}' #{id} not exported: {error}",
                    habit.definition.name
                ));
                continue;
            }
        };
        let path = Path::new("plans")
            .join(&charter.plans_dir)
            .join(format!("{uid}.ics"));
        let logical = path
            .to_str()
            .ok_or_else(|| WorkspaceError::InvalidPath(path.clone()))?;
        let location = ResourceLocation::workspace(
            WorkspacePath::new(logical).map_err(|e| WorkspaceError::Parse(e.to_string()))?,
        );
        if resources
            .iter()
            .any(|resource| resource.location == location)
        {
            return Err(WorkspaceError::Parse(format!(
                "cannot export Habit #{id}: {location} already has a different UID"
            )));
        }
        exports.series.create(habit);
        exports
            .creations
            .push((id, SyncCalendarWrite { location, content }));
    }
    Ok(exports)
}

fn component_address(component: &impl Component) -> (Option<&str>, bool) {
    (
        component.get_uid(),
        component.property_value("RECURRENCE-ID").is_some(),
    )
}

fn render_habit_master(
    habit: &Habit,
    metadata: Option<&serde_json::Value>,
    now: DateTime<Utc>,
) -> Result<String, String> {
    habit.validate()?;
    let root = &habit.definition;
    let block = root.planned.expect("validated recurrence anchor");
    let mut event = Event::new();
    event
        .uid(&root.id.to_string())
        .summary(&root.name)
        .timestamp(now)
        .add_property("RRULE", habit.recurrence_rule.to_ascii_uppercase());
    match (
        habit
            .template
            .as_deref()
            .filter(|_| habit.children.is_empty()),
        root.description.as_deref(),
    ) {
        (Some(template), Some(body)) => {
            event.description(&format!("template: {template}\n\n{body}"));
        }
        (Some(template), None) => {
            event.description(&format!("template: {template}"));
        }
        (None, Some(body)) => {
            event.description(body);
        }
        (None, None) => {}
    }

    let fixed = block.start.offset.filter(|o| o.local_minus_utc() != 0);
    let tzid = fixed.map(fixed_tzid);
    event.append_property(bound_property(
        "DTSTART",
        block.start,
        tzid.as_deref(),
        false,
    )?);
    if let Some(end) = block.end {
        if (end.precision == Precision::Day) != (block.start.precision == Precision::Day)
            || end.offset.is_some() != block.start.offset.is_some()
        {
            return Err("DTEND must use the same time frame as DTSTART".into());
        }
        let end_zone = tzid.as_deref().filter(|_| end.offset == block.start.offset);
        event.append_property(bound_property("DTEND", end, end_zone, true)?);
    }

    append_exclusions(&mut event, block.start, metadata, root.id)?;

    let mut calendar = Calendar::new();
    calendar.push(event);
    let mut content = calendar.to_string();
    if let Some(offset) = fixed {
        const FOOTER: &str = "END:VCALENDAR\r\n";
        let body = content.strip_suffix(FOOTER).expect("calendar footer");
        content = format!("{body}{}{FOOTER}", fixed_timezone(offset));
    }
    Ok(content)
}

fn append_exclusions(
    event: &mut Event,
    anchor: Bound,
    metadata: Option<&serde_json::Value>,
    habit_id: Uuid,
) -> Result<(), String> {
    // Fast-forward already records exclusions. Do not publish a recurrence
    // that brings them back, or drop richer facts not yet understood here.
    let exclusions = text_exclusions(anchor, metadata, habit_id)?;
    let mut exclusions: Vec<_> = exclusions.iter().map(|slot| slot.as_str()).collect();
    exclusions.sort_unstable();
    for slot in exclusions {
        let (kind, value) = slot.split_once(':').expect("canonical slot prefix");
        if value.contains('.') {
            return Err("iCalendar EXDATE cannot represent a fractional second".into());
        }
        let mut property = Property::new("EXDATE", value.replace(['-', ':'], ""));
        if kind == "D" {
            property.add_parameter("VALUE", "DATE");
        }
        event.append_multi_property(property);
    }

    Ok(())
}

fn bound_property(
    name: &str,
    bound: Bound,
    tzid: Option<&str>,
    is_end: bool,
) -> Result<Property, String> {
    if bound.precision == Precision::Day {
        let mut date = bound.local.date();
        if is_end {
            date = date
                .succ_opt()
                .ok_or("all-day end outside supported range")?;
        }
        let mut property = Property::new(name, date.format("%Y%m%d").to_string());
        property.add_parameter("VALUE", "DATE");
        return Ok(property);
    }
    if tzid.is_none()
        && let Some(offset) = bound.offset
    {
        let utc = bound
            .local
            .checked_sub_offset(offset)
            .ok_or("time outside supported range")?;
        return Ok(Property::new(
            name,
            utc.format("%Y%m%dT%H%M%SZ").to_string(),
        ));
    }
    let mut property = Property::new(name, bound.local.format("%Y%m%dT%H%M%S").to_string());
    if let Some(tzid) = tzid {
        property.add_parameter("TZID", tzid);
    }
    Ok(property)
}
