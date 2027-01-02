//! Create native Habit masters without routing them through legacy Plan stamping.

use std::collections::{BTreeMap, HashSet};
use std::path::{Path, PathBuf};

use chrono::{DateTime, Local, Utc};
use icalendar::{Calendar, CalendarComponent, Component, Event, Property};
use uuid::Uuid;

use crate::domain::Habit;
use crate::domain::time::{Bound, Precision};
use crate::workspace::resource::{ResourceLocation, WorkspacePath};
use crate::workspace::{Workspace, WorkspaceError};

use super::habit_adoption::PlanResourceState;
use super::habit_fields::{SeriesBlock, SeriesExceptions, description, facts};
use super::habit_series::{HabitClosure, HabitSeriesInput, has_series_bases};
use super::habit_time::fixed_timezone;
use super::reconcile::SyncCalendarWrite;
use super::sync_store::PlansSyncStore;

#[derive(Default)]
pub struct HabitExports {
    pub creations: Vec<(Uuid, SyncCalendarWrite)>,
    pub existing: HashSet<ResourceLocation>,
    pub series: HabitSeriesInput,
    pub warnings: Vec<String>,
}

/// Plan first publication and identify existing native series. Matching
/// resources are kept out of legacy sync and occurrence stamping. A synced
/// series that is gone was deleted on the calendar, and completes its Habit.
pub fn plan_habit_exports(
    workspace: &Workspace,
    resources: &[PlanResourceState],
    sidecars: &BTreeMap<PathBuf, serde_json::Value>,
    store: &PlansSyncStore,
    now: DateTime<Local>,
    host_zone: Option<&str>,
    hold_absent: bool,
) -> Result<HabitExports, WorkspaceError> {
    let mut exports = HabitExports::default();
    exports.series.host_zone = host_zone.map(str::to_owned);
    let mut habits = BTreeMap::new();
    // An event a one-off Action links is that Action's, even when a Habit
    // made one-off and ended there once claimed its UID.
    let linked: HashSet<Uuid> = workspace
        .charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .filter(|a| a.action.native_occurrence.is_none())
        .filter_map(|a| a.action.plan_id)
        .collect();
    for charter in &workspace.charters {
        let Some(collection) = charter.plans_dir.as_deref() else {
            for habit in &charter.habits {
                exports.warnings.push(format!(
                    "Habit '{}' not exported: its charter's document declares no id, so it has no calendar collection",
                    habit.definition.name
                ));
            }
            continue;
        };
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
            let metadata = sidecars.get(collection);
            let uid = super::habit_adoption::habit_uid(id, metadata);
            if habit.definition.state.is_terminal()
                && linked.contains(&super::ics::plan_id_from_ics_uid(&uid))
            {
                continue;
            }
            if habits
                .insert(uid.clone(), (charter, collection, habit, metadata))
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

    exports.series.written = super::habit_series::written_zones(store)?;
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
        let (charter, _, habit, metadata) = habits[uid];
        if !habit.definition.state.is_terminal()
            && charter.habits_file.is_some()
            && let Some(event) = calendar
                .components
                .iter()
                .filter_map(CalendarComponent::as_event)
                .find(|event| event.property_value("RECURRENCE-ID").is_none())
            // A master without RRULE is a kind change, proposed by adoption:
            // the Habit and its occurrences wait for the answer.
            && event.property_value("RRULE").is_some()
            && let Err(error) = exports
                .series
                .observe(
                    habit,
                    charter,
                    resource,
                    &calendar,
                    event,
                    metadata,
                )
        {
            exports.warnings.push(format!(
                "Habit UID {uid} held at {}: {error}",
                resource.location
            ));
        }
    }

    exports.warnings.append(&mut exports.series.warnings);

    for (uid, (charter, collection, habit, metadata)) in habits {
        let id = habit.definition.id;
        if observed.contains(&uid) || habit.definition.state.is_terminal() {
            continue;
        }
        // While a calendar resource is held, a synced series' absence is not
        // a deletion: the held resource may be it, so neither close the Habit
        // nor write its series again.
        if hold_absent && has_series_bases(store, id) {
            continue;
        }
        if has_series_bases(store, id)
            && let Some(habits_file) = charter.habits_file.clone()
        {
            exports.series.close(HabitClosure {
                habit_id: id,
                name: habit.definition.name.clone(),
                habits_file,
                closed: Bound::minute(now),
            });
            continue;
        }
        let content = if uid != id.to_string() {
            Err("recreating a previously linked calendar resource is not supported yet".into())
        } else if has_pending_overrides(metadata, id) {
            // The master writer writes no override, so a waiting move would go.
            Err("cannot recreate a Habit resource with pending occurrence overrides".into())
        } else {
            render_habit_master(habit, metadata, now.to_utc(), host_zone)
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
            .join(collection)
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
        exports
            .series
            .create(habit, charter, metadata)
            .map_err(WorkspaceError::Parse)?;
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

fn has_pending_overrides(metadata: Option<&serde_json::Value>, id: Uuid) -> bool {
    facts(metadata, id)
        .ok()
        .flatten()
        .and_then(|facts| facts.get("pending_overrides"))
        .is_some_and(|overrides| {
            overrides
                .as_object()
                .is_none_or(|overrides| !overrides.is_empty())
        })
}

pub(super) fn render_habit_master(
    habit: &Habit,
    metadata: Option<&serde_json::Value>,
    now: DateTime<Utc>,
    host_zone: Option<&str>,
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
    if let Some(body) = description(habit) {
        event.description(&body);
    }
    let facts = facts(metadata, root.id)?;
    let series_block = SeriesBlock::local(habit, facts, host_zone);
    for property in series_block.properties()? {
        event.append_property(property);
    }
    for property in SeriesExceptions::local(facts)?.properties()? {
        event.append_multi_property(property);
    }
    let fixed = block
        .start
        .offset
        .filter(|o| o.local_minus_utc() != 0 && series_block.frame.starts_with("ClearHead-UTC"));

    let mut calendar = Calendar::new();
    calendar.push(event);
    let mut content = super::ics_write::write(calendar);
    let mut zones = match fixed {
        Some(offset) => vec![fixed_timezone(offset)],
        None if super::habit_time::iana_frame(&series_block.frame) => {
            vec![super::habit_time::iana_timezone(
                &series_block.frame,
                block.start.local,
            )?]
        }
        None => vec![],
    };
    // An end in a zone of its own needs that zone defined too (Decision 81).
    if let (Some(end_frame), Some(end)) = (&series_block.end_frame, block.end)
        && super::habit_time::iana_frame(end_frame)
    {
        zones.push(super::habit_time::iana_timezone(end_frame, end.local)?);
    }
    let zone = zones.concat();
    if !zone.is_empty() {
        const FOOTER: &str = "END:VCALENDAR\r\n";
        let body = content.strip_suffix(FOOTER).expect("calendar footer");
        content = format!("{body}{zone}{FOOTER}");
    }
    Ok(content)
}

pub(super) fn bound_property(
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
