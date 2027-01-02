//! ICS schedule file parser and exporter.
//!
//! **Parse direction** (`ics → domain`): non-override VEVENT and VTODO
//! components become one-off or recurring [`Plan`]s. `RRULE` changes Plan
//! cardinality; it does not classify the component as a different domain type.
//!
//! **Export direction** (`domain → ics`): converts [`Plan`]s through the
//! configured VEVENT or VTODO codec. [`Action`] rendering supplies the richer
//! VTODO integration profile for linked one-off and recurring realizations.

use crate::config::PlanComponentKind;
use crate::domain::time::{
    Bound, Planned, Precision, planned_end, planned_start, with_planned_end,
};
use crate::domain::{Action, ActionState, Plan, Recurrence};
use crate::workspace::store::WorkspaceError;
use chrono::{DateTime, FixedOffset, Local, NaiveDateTime, TimeZone, Timelike, Utc};
use icalendar::{
    Calendar, CalendarComponent, CalendarDateTime, Component, DatePerhapsTime, Event, EventLike,
    Property, Todo, TodoStatus,
};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use uuid::{Uuid, uuid};

/// A parsed `.ics` file entry — the workspace-layer representation of a scheduled plan.
///
/// Carries the source file path and the RFC 5545 deviations (`EXDATE`,
/// `RECURRENCE-ID` overrides) alongside the domain [`Plan`]. Deviations are an
/// iCalendar *projection* concern and deliberately live here, not on the pure
/// domain [`Plan`]: occurrences are rendered as `master + deviations` at the
/// workspace boundary, and `.plan` alone stays iCalendar-ignorant.
#[derive(Debug, Clone)]
pub struct ICSPlan {
    pub path: PathBuf,
    pub plan: Plan,
    /// The end of the Plan's planned block: `DTEND`, or `DTSTART` plus `DURATION`.
    pub schedule_end: Option<DateTime<Local>>,
    /// The planned block in the frame the calendar wrote it, for a new Action.
    pub planned: Option<Planned>,
    /// The zone DTSTART names (its TZID), which with `planned` is the form the
    /// calendar holds the block in.
    pub start_zone: Option<String>,
    /// The zone DTEND names, when the component has a DTEND at all.
    pub end_zone: Option<Option<String>>,
    /// Task-client fields present only when the observed codec is VTODO.
    pub task_fields: Option<PlanTaskFields>,
    /// Observed wire codec. Mutation follows the resource being patched rather
    /// than assuming the workspace's current configured codec during migration.
    pub component_kind: PlanComponentKind,
}

/// Interoperable Action fields exposed by the VTODO task-client profile.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlanTaskFields {
    pub state: ActionState,
    pub completed_at: Option<DateTime<Local>>,
    pub priority: Option<u32>,
    pub contexts: Option<Vec<String>>,
}

/// Namespace UUID for deriving deterministic Plan identities.
const ICS_NAMESPACE: Uuid = uuid!("6ba7b810-9dad-11d1-80b4-00c04fd430c8");
/// Derive the stable domain Plan ID for an iCalendar UID.
pub fn plan_id_from_ics_uid(uid: &str) -> uuid::Uuid {
    Uuid::new_v5(&ICS_NAMESPACE, uid.as_bytes())
}

/// Observe event/task identities without requiring a legacy Plan-compatible
/// schedule (native Habits can use custom time zones). No filesystem reads.
/// Why a plans resource does not read cleanly, or `None` when it does
/// (ics_schedule_spec.md, VEVENT-only integration): it does not parse, holds
/// no event or task, or has a component without a UID or a master without
/// SUMMARY or DTSTART. (A start or end that is present but cannot be read
/// still refuses the sync, as before.) Sync holds such
/// a resource and, while any is held, reads no event as deleted, because the
/// held one may be the event it is missing.
pub fn unreadable_reason(content: &str) -> Option<String> {
    let calendar: Calendar = match content.parse() {
        Ok(calendar) => calendar,
        Err(error) => return Some(format!("does not parse: {error}")),
    };
    let mut components = 0;
    for component in &calendar.components {
        let problem = match component {
            CalendarComponent::Event(event) => component_problem(event),
            CalendarComponent::Todo(todo) => component_problem(todo),
            _ => continue,
        };
        components += 1;
        if problem.is_some() {
            return problem;
        }
    }
    (components == 0).then(|| "holds no event".to_owned())
}

fn component_problem<T: Component>(component: &T) -> Option<String> {
    let Some(uid) = component.get_uid() else {
        return Some("an event has no UID".to_owned());
    };
    if component.property_value("RECURRENCE-ID").is_some() {
        return None;
    }
    if component.get_summary().is_none() {
        return Some(format!("event {uid} has no SUMMARY"));
    }
    component
        .properties()
        .get("DTSTART")
        .is_none()
        .then(|| format!("event {uid} has no DTSTART"))
}

pub fn calendar_component_uids(content: &str) -> Result<Vec<String>, WorkspaceError> {
    let calendar: Calendar = content.parse().map_err(WorkspaceError::Parse)?;
    Ok(calendar
        .components
        .iter()
        .filter_map(|component| match component {
            CalendarComponent::Event(event) => event.get_uid(),
            CalendarComponent::Todo(todo) => todo.get_uid(),
            _ => None,
        })
        .map(str::to_owned)
        .collect())
}

/// Parse Plan resources from bytes already supplied by a host.
///
/// Every non-override VEVENT or VTODO is a Plan, whether one-off or recurring.
/// A UID may have exactly one master and all of its overrides must use that
/// master's component kind; ambiguous mixed resources are rejected before any
/// caller can select a traversal-order winner.
///
/// `logical_path` is provenance only; parsing never reads it.
pub fn parse_ics(content: &str, logical_path: &Path) -> Result<Vec<ICSPlan>, WorkspaceError> {
    let calendar: Calendar = content
        .parse()
        .map_err(|e: String| WorkspaceError::Parse(e))?;

    validate_plan_component_identities(&calendar, logical_path)?;

    let events: Vec<&Event> = calendar
        .components
        .iter()
        .filter_map(|component| match component {
            CalendarComponent::Event(event) => Some(event),
            _ => None,
        })
        .collect();
    let todos: Vec<&Todo> = calendar
        .components
        .iter()
        .filter_map(|component| match component {
            CalendarComponent::Todo(todo) => Some(todo),
            _ => None,
        })
        .collect();

    let mut plans = Vec::new();
    for event in events
        .iter()
        .copied()
        .filter(|event| event.property_value("RECURRENCE-ID").is_none())
    {
        plans.extend(component_to_plan(
            event,
            logical_path,
            PlanComponentKind::VEvent,
        )?);
    }

    for todo in todos
        .iter()
        .copied()
        .filter(|todo| todo.property_value("RECURRENCE-ID").is_none())
    {
        let Some(mut ics_plan) = component_to_plan(todo, logical_path, PlanComponentKind::VTodo)?
        else {
            continue;
        };
        ics_plan.task_fields = Some(PlanTaskFields {
            state: vtodo_state(todo),
            completed_at: todo
                .get_completed()
                .map(|value| value.with_timezone(&Local)),
            priority: todo.get_priority().filter(|value| (1..=9).contains(value)),
            contexts: parse_categories(todo),
        });
        plans.push(ics_plan);
    }

    Ok(plans)
}

pub(super) fn validate_plan_component_identities(
    calendar: &Calendar,
    logical_path: &Path,
) -> Result<(), WorkspaceError> {
    let mut masters: BTreeMap<String, Vec<PlanComponentKind>> = BTreeMap::new();
    let mut overrides: Vec<(String, PlanComponentKind)> = Vec::new();

    for component in &calendar.components {
        let (uid, kind, recurrence_id) = match component {
            CalendarComponent::Event(event) => (
                event.get_uid(),
                PlanComponentKind::VEvent,
                event.property_value("RECURRENCE-ID"),
            ),
            CalendarComponent::Todo(todo) => (
                todo.get_uid(),
                PlanComponentKind::VTodo,
                todo.property_value("RECURRENCE-ID"),
            ),
            _ => continue,
        };
        let Some(uid) = uid else { continue };
        if recurrence_id.is_some() {
            overrides.push((uid.to_string(), kind));
        } else {
            masters.entry(uid.to_string()).or_default().push(kind);
        }
    }

    for (uid, kinds) in &masters {
        if kinds.len() > 1 {
            let observed = kinds
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .join(", ");
            return Err(WorkspaceError::Parse(format!(
                "{} contains duplicate Plan masters for UID {uid}: {observed}",
                logical_path.display()
            )));
        }
    }
    for (uid, override_kind) in overrides {
        if let Some(master_kinds) = masters.get(&uid)
            && master_kinds.first() != Some(&override_kind)
        {
            return Err(WorkspaceError::Parse(format!(
                "{} mixes {} override with {} master for Plan UID {uid}",
                logical_path.display(),
                override_kind,
                master_kinds[0]
            )));
        }
    }
    Ok(())
}

/// Build an [`ICSPlan`] from a Plan component's shared fields.
/// Returns `None` if required Plan identity, label, or DTSTART is missing, and
/// an error if DTSTART or DTEND is present but cannot be read.
fn component_to_plan<T: Component>(
    component: &T,
    path: &Path,
    component_kind: PlanComponentKind,
) -> Result<Option<ICSPlan>, WorkspaceError> {
    let (Some(uid), Some(summary)) = (component.get_uid(), component.get_summary()) else {
        return Ok(None);
    };
    for key in ["DTSTART", "DTEND"] {
        read_bound(component, key).map_err(|reason| {
            WorkspaceError::Parse(format!("{}: Plan {uid}: {reason}", path.display()))
        })?;
    }

    let plan_id = plan_id_from_ics_uid(uid);
    let Some(dtstart) = parse_dtstart(component) else {
        return Ok(None);
    };
    let recurrence = component
        .property_value("RRULE")
        .and_then(Recurrence::from_rrule_str);

    let (template_name, description) = component
        .get_description()
        .map(parse_description_directives)
        .unwrap_or((None, None));

    let schedule_end = scheduled_end(component);
    Ok(Some(ICSPlan {
        path: path.to_path_buf(),
        planned: written_block(component, schedule_end),
        start_zone: component
            .properties()
            .get("DTSTART")
            .and_then(|start| start.params().get("TZID"))
            .map(|tzid| tzid.value().to_owned()),
        end_zone: component
            .properties()
            .get("DTEND")
            .map(|end| end.params().get("TZID").map(|tzid| tzid.value().to_owned())),
        schedule_end,
        task_fields: None,
        component_kind,
        plan: Plan {
            id: plan_id,
            name: summary.to_string(),
            description,
            recurrence,
            dtstart: Some(dtstart),
            external_id: Some(uid.to_string()),
            template_name,
            ..Default::default()
        },
    }))
}

/// Parse directives and description body from a Plan component DESCRIPTION.
///
/// Leading `key: value` lines are consumed as directives until a blank line
/// or a non-matching line is encountered. The remainder is the description body.
///
/// Supported directives:
/// - `template: <name>` — binds a template for structural instantiation
///
/// Returns `(template_name, description)`.
pub(crate) fn parse_description_directives(desc: &str) -> (Option<String>, Option<String>) {
    let mut template: Option<String> = None;
    let mut body_start = 0usize;

    for line in desc.lines() {
        if line.trim().is_empty() {
            body_start += line.len() + 1;
            break;
        }
        if let Some(val) = line.strip_prefix("template: ") {
            let val = val.trim();
            if !val.is_empty() {
                template = Some(val.to_string());
            }
            body_start += line.len() + 1;
        } else {
            // Non-directive line — everything from here is description body
            break;
        }
    }

    let rest = if body_start < desc.len() {
        let s = desc[body_start..].trim();
        if s.is_empty() {
            None
        } else {
            Some(s.to_string())
        }
    } else {
        None
    };

    (template, rest)
}

/// The planned block as the calendar wrote it (ics_schedule_spec.md: time
/// frames are preserved): a date stays a date, a floating time floating, and a
/// UTC time `Z`. A TZID time is read as the host's wall time: an Action whose
/// text names a zone keeps it, because the reconcile step compares instants and
/// moves the text's own bounds (`with_planned_start`), never this block
/// (Decision 81). The end takes the start's frame.
fn written_block<T: Component>(component: &T, end: Option<DateTime<Local>>) -> Option<Planned> {
    let timed = |local: NaiveDateTime, offset: Option<FixedOffset>| Bound {
        local,
        offset,
        zone: None,
        precision: if local.second() == 0 && local.nanosecond() == 0 {
            Precision::Minute
        } else {
            Precision::Second
        },
    };
    let start = match start_value(component)? {
        DatePerhapsTime::Date(date) => Bound {
            local: date.and_time(chrono::NaiveTime::MIN),
            offset: None,
            zone: None,
            precision: Precision::Day,
        },
        DatePerhapsTime::DateTime(CalendarDateTime::Floating(local)) => timed(local, None),
        DatePerhapsTime::DateTime(CalendarDateTime::Utc(utc)) => {
            timed(utc.naive_utc(), FixedOffset::east_opt(0))
        }
        zoned => Bound::minute(date_perhaps_time_to_local(zoned)?),
    };
    // Seeding the end with the start makes with_planned_end shift it in the
    // start's frame rather than reading it as local time.
    with_planned_end(
        Some(Planned {
            start,
            end: Some(start),
        }),
        end,
    )
}

fn parse_dtstart<T: Component>(component: &T) -> Option<DateTime<Local>> {
    date_perhaps_time_to_local(start_value(component)?)
}

/// RFC 5545 3.3.5 forbids a TZID on a UTC time (`Z`). A TZID that itself
/// names UTC agrees with the `Z`, so such a time reads as UTC; any other TZID
/// contradicts it and the value cannot be read.
pub(super) fn tzid_names_utc(tzid: &str) -> bool {
    tzid.eq_ignore_ascii_case("UTC") || tzid.eq_ignore_ascii_case("Etc/UTC")
}

/// A DTSTART or DTEND as written, or why it cannot be read. A bound that is
/// present but unreadable is an error, never "no bound": read as absent, it
/// would unschedule or reshape the Action it mirrors.
fn read_bound<T: Component>(component: &T, key: &str) -> Result<Option<DatePerhapsTime>, String> {
    let Some(property) = component.properties().get(key) else {
        return Ok(None);
    };
    let value = property.value();
    let tzid = property.params().get("TZID").map(|param| param.value());
    if let (Some(wall), Some(tzid)) = (value.strip_suffix('Z'), tzid) {
        if !tzid_names_utc(tzid) {
            return Err(format!(
                "{key} '{value}' is a UTC time with TZID={tzid}, which contradicts it (RFC 5545 3.3.5)"
            ));
        }
        let utc = NaiveDateTime::parse_from_str(wall, "%Y%m%dT%H%M%S")
            .map_err(|_| format!("{key} '{value}' is not a date-time"))?;
        return Ok(Some(CalendarDateTime::Utc(utc.and_utc()).into()));
    }
    let parsed = DatePerhapsTime::from_property(property)
        .ok_or_else(|| format!("{key} '{value}' is not a date or date-time"))?;
    if date_perhaps_time_to_local(parsed.clone()).is_none() {
        return Err(format!(
            "{key} '{value}' names a time zone ClearHead cannot resolve"
        ));
    }
    Ok(Some(parsed))
}

fn start_value<T: Component>(component: &T) -> Option<DatePerhapsTime> {
    read_bound(component, "DTSTART").ok().flatten()
}

/// The DTEND as written, unless it equals a DATE-TIME DTSTART: RFC 5545
/// 3.6.1 ends an event without DTEND at its start, so the two say the same.
fn end_value<T: Component>(component: &T) -> Option<DatePerhapsTime> {
    let end = read_bound(component, "DTEND").ok().flatten()?;
    let start = start_value(component);
    let zero_length = matches!(start, Some(DatePerhapsTime::DateTime(_)))
        && start.and_then(date_perhaps_time_to_local) == date_perhaps_time_to_local(end.clone());
    (!zero_length).then_some(end)
}

/// The planned block's end (Decision 51): `DTEND`, or `DTSTART` plus
/// `DURATION`. A VTODO's `DUE` is a deadline, not a block end, and is not read.
pub(crate) fn scheduled_end<T: Component>(component: &T) -> Option<DateTime<Local>> {
    if let Some(end) = end_value(component) {
        return date_perhaps_time_to_local(end);
    }
    let start = start_value(component).and_then(date_perhaps_time_to_local)?;
    let duration = iso8601::duration(component.property_value("DURATION")?).ok()?;
    Some(start + chrono::Duration::from_std(duration.into()).ok()?)
}

/// Write the planned block's start as `DTSTART`, in its written frame.
pub(crate) fn set_start<T: Component + EventLike>(
    component: &mut T,
    planned: Option<&Planned>,
    host: Option<&str>,
) {
    component.remove_starts();
    if let Some(property) = planned.and_then(|p| block_property(p, false, host)) {
        component.append_property(property);
    }
}

/// Write the planned block's end on a VEVENT as `DTEND`, in its written frame.
pub(crate) fn set_event_end(event: &mut Event, planned: Option<&Planned>, host: Option<&str>) {
    event.remove_ends();
    event.remove_property("DURATION");
    if let Some(property) = planned.and_then(|p| block_property(p, true, host)) {
        event.append_property(property);
    }
}

/// One bound of a planned block as written (ics_schedule_spec.md: time frames
/// are preserved): a date is a `VALUE=DATE`, a time without an offset is in
/// the sync host's zone (`host`, Decision 77; floating when the host has no
/// zone name), one with a zone written in its text is in that zone, and one
/// with an offset is the UTC instant it names. A block
/// whose bounds differ in frame, which one RFC 5545 component cannot hold, is
/// written as UTC instants.
fn block_property(planned: &Planned, is_end: bool, host: Option<&str>) -> Option<Property> {
    let (name, bound) = if is_end {
        ("DTEND", planned.end?)
    } else {
        ("DTSTART", planned.start)
    };
    // Each end may be in its own zone (RFC 5545 allows a TZID on each).
    let frame = |b: Bound| (b.precision == Precision::Day, b.offset.is_some());
    if planned
        .end
        .is_none_or(|end| frame(end) == frame(planned.start))
    {
        // A zone written in the text is the time's own zone, not the host's.
        let own = bound.zone.map(|zone| zone.name());
        if let Ok(property) = super::habit_projection::bound_property(
            name,
            bound,
            own.or(host.filter(|_| bound.offset.is_none())),
            is_end,
        ) {
            return Some(property);
        }
    }
    let at = if is_end {
        bound.end_instant()
    } else {
        bound.at()
    };
    let utc = at.with_timezone(&Utc).format("%Y%m%dT%H%M%SZ");
    Some(Property::new(name, utc.to_string()))
}

/// Write the planned block's end on a VTODO as a `DURATION` from its start.
/// RFC 5545 forbids `DURATION` beside `DUE`. ClearHead writes no `DUE`; one
/// another client wrote is preserved, and the block end then stays local.
pub(crate) fn set_todo_end(
    todo: &mut Todo,
    start: Option<DateTime<Local>>,
    end: Option<DateTime<Local>>,
) {
    todo.remove_property("DURATION");
    if todo.property_value("DUE").is_some() {
        return;
    }
    if let (Some(start), Some(end)) = (start, end)
        && end > start
    {
        todo.append_property(Property::from(end - start));
    }
}

/// Convert every RFC 5545 date form accepted by the parser into ClearHead's
/// local-time domain representation. UTC instants remain exact; floating and
/// all-day values intentionally use the machine's local zone; IANA TZIDs are
/// resolved in their declared zone before conversion. Unknown/custom TZIDs
/// are rejected rather than silently interpreted in the wrong zone.
fn date_perhaps_time_to_local(value: DatePerhapsTime) -> Option<DateTime<Local>> {
    match value {
        DatePerhapsTime::DateTime(CalendarDateTime::Floating(naive)) => {
            Local.from_local_datetime(&naive).earliest()
        }
        DatePerhapsTime::DateTime(CalendarDateTime::Utc(utc)) => Some(utc.with_timezone(&Local)),
        DatePerhapsTime::DateTime(value @ CalendarDateTime::WithTimezone { .. }) => {
            value.try_into_utc().map(|utc| utc.with_timezone(&Local))
        }
        DatePerhapsTime::Date(naive_date) => Local
            .from_local_datetime(&naive_date.and_hms_opt(0, 0, 0)?)
            .earliest(),
    }
}

fn vtodo_state(todo: &Todo) -> ActionState {
    let standard_status = todo.get_status();
    let blocked = matches!(standard_status, Some(TodoStatus::NeedsAction) | None)
        && todo
            .property_value("X-CLEARHEAD-STATUS")
            .is_some_and(|value| value.eq_ignore_ascii_case("blocked"));
    if blocked {
        return ActionState::BlockedOrAwaiting;
    }
    match standard_status {
        Some(TodoStatus::InProcess) => ActionState::InProgress,
        Some(TodoStatus::Completed) => ActionState::Completed,
        Some(TodoStatus::Cancelled) => ActionState::Cancelled,
        Some(TodoStatus::NeedsAction) | None => {
            if todo.get_percent_complete() == Some(100) || todo.get_completed().is_some() {
                ActionState::Completed
            } else {
                ActionState::NotStarted
            }
        }
    }
}

/// Action-owned fields projected through a one-off Plan integration profile.
/// Transport metadata, alarms, and vendor extensions deliberately stay out of
/// this value and are preserved when an existing resource is updated.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlanActionProjection {
    /// Native ClearHead Action identity, independent of the interoperable UID.
    pub id: Uuid,
    /// Original RFC 5545 identity. Never rewritten merely to fit Action's UUID.
    pub uid: String,
    pub scheduled_at: Option<DateTime<Local>>,
    pub scheduled_end: Option<DateTime<Local>>,
    /// The block in the frame the calendar wrote it (ICSPlan::planned).
    pub planned: Option<Planned>,
    pub state: ActionState,
    pub title: String,
    pub description: Option<String>,
    pub priority: Option<u32>,
    pub contexts: Option<Vec<String>>,
    pub completed_at: Option<DateTime<Local>>,
}

fn parse_categories(todo: &Todo) -> Option<Vec<String>> {
    let single = todo.properties().get("CATEGORIES").into_iter();
    let multiple = todo
        .multi_properties()
        .get("CATEGORIES")
        .into_iter()
        .flatten();
    let mut categories = single
        .chain(multiple)
        .flat_map(|property| split_text_list(property.value()))
        .filter(|value| !value.is_empty())
        .collect::<Vec<_>>();
    categories.sort();
    categories.dedup();
    (!categories.is_empty()).then_some(categories)
}

/// Split an RFC 5545 comma-separated TEXT list and decode standard TEXT
/// escapes. ClearHead context names use commas as separators and therefore do
/// not represent a literal comma inside one category, so an escaped comma
/// (`\,`) separates too.
fn split_text_list(value: &str) -> Vec<String> {
    let mut values = vec![String::new()];
    let mut chars = value.chars();
    while let Some(ch) = chars.next() {
        match ch {
            '\\' => match chars.next() {
                Some(',') => values.push(String::new()),
                Some('n' | 'N') => values.last_mut().unwrap().push('\n'),
                Some(next) => values.last_mut().unwrap().push(next),
                None => values.last_mut().unwrap().push('\\'),
            },
            ',' => values.push(String::new()),
            other => values.last_mut().unwrap().push(other),
        }
    }
    values
        .into_iter()
        .map(|value| value.trim().to_string())
        .collect()
}

// ============================================================================
// Export direction: domain → iCalendar string
// ============================================================================

/// Convert one recurring [`Plan`] to its canonical VTODO master.
/// Populate the fields shared by both Plan component codecs.
fn populate_plan_component<T: Component + EventLike>(component: &mut T, plan: &Plan) {
    patch_plan_component_text(component, plan);
    component.remove_starts();
    if let Some(dtstart) = plan.dtstart {
        component.starts(dtstart.with_timezone(&Utc));
    }
}

/// Patch only non-temporal Plan fields during a codec conversion. `DTSTART`
/// and `DURATION` are copied from the observed component verbatim so a codec
/// swap never rewrites the recurrence anchor's value type or `TZID` frame into
/// UTC.
fn patch_plan_component_text<T: Component>(component: &mut T, plan: &Plan) {
    component.remove_property("SUMMARY").summary(&plan.name);
    component.remove_property("RRULE");
    if let Some(recurrence) = &plan.recurrence {
        let recurrence = recurrence.to_string();
        component.add_property(
            "RRULE",
            recurrence.strip_prefix("R:").unwrap_or(&recurrence),
        );
    }
    component.remove_description();
    let mut description = Vec::new();
    if let Some(template) = &plan.template_name {
        description.push(format!("template: {template}"));
    }
    if let Some(text) = &plan.description {
        description.push(text.clone());
    }
    if !description.is_empty() {
        component.description(&description.join("\n"));
    }
}

/// Convert one [`Plan`] to the VTODO Plan codec.
pub fn plan_to_vtodo(plan: &Plan) -> Todo {
    let mut todo = Todo::new();
    let uid = plan
        .external_id
        .clone()
        .unwrap_or_else(|| plan.id.to_string());
    todo.uid(&uid);
    populate_plan_component(&mut todo, plan);
    todo.done()
}

/// Convert one [`Plan`] to the default VEVENT Plan codec.
pub fn plan_to_vevent(plan: &Plan) -> Event {
    let mut event = Event::new();
    let uid = plan
        .external_id
        .clone()
        .unwrap_or_else(|| plan.id.to_string());
    event.uid(&uid);
    populate_plan_component(&mut event, plan);
    event.done()
}

/// Convert [`Plan`]s to an iCalendar document using the selected component.
pub fn plans_to_icalendar_with_component(
    plans: &[Plan],
    component_kind: PlanComponentKind,
) -> String {
    let mut calendar = Calendar::new()
        .name("ClearHead Plans")
        .description("Schedules managed by ClearHead")
        .done();

    for plan in plans {
        match component_kind {
            PlanComponentKind::VEvent => calendar.push(plan_to_vevent(plan)),
            PlanComponentKind::VTodo => calendar.push(plan_to_vtodo(plan)),
        };
    }

    calendar.to_string()
}

/// Convert Plans to the legacy VTODO representation.
///
/// New call sites should use [`plans_to_icalendar_with_component`].
pub fn plans_to_icalendar(plans: &[Plan]) -> String {
    plans_to_icalendar_with_component(plans, PlanComponentKind::VTodo)
}

/// Render one Plan resource while preserving unowned calendar content.
pub fn render_plan_resource_with_component(
    existing: Option<&str>,
    plan: &Plan,
    component_kind: PlanComponentKind,
) -> Result<String, WorkspaceError> {
    let Some(existing) = existing else {
        return Ok(plans_to_icalendar_with_component(
            std::slice::from_ref(plan),
            component_kind,
        ));
    };
    let mut calendar: Calendar = existing.parse().map_err(WorkspaceError::Parse)?;
    validate_plan_component_identities(&calendar, Path::new("calendar resource"))?;
    let uid = plan
        .external_id
        .clone()
        .unwrap_or_else(|| plan.id.to_string());
    let observed_kind = calendar
        .components
        .iter()
        .find_map(|component| match component {
            CalendarComponent::Event(event)
                if event.get_uid() == Some(uid.as_str())
                    && event.property_value("RECURRENCE-ID").is_none() =>
            {
                Some(PlanComponentKind::VEvent)
            }
            CalendarComponent::Todo(todo)
                if todo.get_uid() == Some(uid.as_str())
                    && todo.property_value("RECURRENCE-ID").is_none() =>
            {
                Some(PlanComponentKind::VTodo)
            }
            _ => None,
        });
    let Some(observed_kind) = observed_kind else {
        return Err(WorkspaceError::Parse(format!(
            "Plan {uid} not found in calendar resource"
        )));
    };

    match (observed_kind, component_kind) {
        (PlanComponentKind::VEvent, PlanComponentKind::VEvent) => {
            for component in &mut calendar.components {
                if let CalendarComponent::Event(event) = component
                    && event.get_uid() == Some(uid.as_str())
                    && event.property_value("RECURRENCE-ID").is_none()
                {
                    populate_plan_component(event, plan);
                }
            }
        }
        (PlanComponentKind::VTodo, PlanComponentKind::VTodo) => {
            for component in &mut calendar.components {
                if let CalendarComponent::Todo(todo) = component
                    && todo.get_uid() == Some(uid.as_str())
                    && todo.property_value("RECURRENCE-ID").is_none()
                {
                    populate_plan_component(todo, plan);
                }
            }
        }
        (PlanComponentKind::VTodo, PlanComponentKind::VEvent) => {
            for component in &mut calendar.components {
                let replacement = match component {
                    CalendarComponent::Todo(todo) if todo.get_uid() == Some(uid.as_str()) => {
                        let is_master = todo.property_value("RECURRENCE-ID").is_none();
                        let mut event = todo_as_event(todo);
                        if is_master {
                            patch_plan_component_text(&mut event, plan);
                        }
                        Some(CalendarComponent::Event(event))
                    }
                    _ => None,
                };
                if let Some(replacement) = replacement {
                    *component = replacement;
                }
            }
        }
        (PlanComponentKind::VEvent, PlanComponentKind::VTodo) => {
            for component in &mut calendar.components {
                let replacement = match component {
                    CalendarComponent::Event(event) if event.get_uid() == Some(uid.as_str()) => {
                        let is_master = event.property_value("RECURRENCE-ID").is_none();
                        let mut todo = event_as_todo(event);
                        if is_master {
                            patch_plan_component_text(&mut todo, plan);
                        }
                        Some(CalendarComponent::Todo(todo))
                    }
                    _ => None,
                };
                if let Some(replacement) = replacement {
                    *component = replacement;
                }
            }
        }
    }
    Ok(calendar.to_string())
}

fn copy_component(
    source: &impl Component,
    target: &mut impl Component,
    omitted_properties: &[&str],
) {
    for property in source.properties().values() {
        if !omitted_properties.contains(&property.key()) {
            target.append_property(property.clone());
        }
    }
    for property in source.multi_properties().values().flatten() {
        if !omitted_properties.contains(&property.key()) {
            target.append_multi_property(property.clone());
        }
    }
    for child in source.components() {
        target.append_component(child.clone());
    }
}

/// A VTODO's block end is its `DURATION`, which a VEVENT also accepts. Its
/// `DUE` is a deadline with no VEVENT equivalent, so it is not carried over:
/// a deadline never becomes a block end (Decision 51).
fn todo_as_event(source: &Todo) -> Event {
    let mut target = Event::new();
    copy_component(
        source,
        &mut target,
        &["DUE", "STATUS", "COMPLETED", "PERCENT-COMPLETE"],
    );
    target
}

/// A VTODO cannot carry `DTEND`, so a VEVENT's end becomes a `DURATION` from
/// its start.
fn event_as_todo(source: &Event) -> Todo {
    let mut target = Todo::new();
    copy_component(source, &mut target, &["DTEND"]);
    if source.properties().contains_key("DTEND") {
        let start = start_value(source).and_then(date_perhaps_time_to_local);
        set_todo_end(&mut target, start, scheduled_end(source));
    }
    target
}

/// Render a Plan through the legacy VTODO codec.
///
/// New call sites should use [`render_plan_resource_with_component`].
pub fn render_plan_resource(existing: Option<&str>, plan: &Plan) -> Result<String, WorkspaceError> {
    render_plan_resource_with_component(existing, plan, PlanComponentKind::VTodo)
}

/// Map [`ActionState`] to the closest standard iCalendar [`TodoStatus`].
///
/// RFC 5545 has no blocked state. We expose blocked actions as actionable to
/// generic clients and preserve the exact state in `X-CLEARHEAD-STATUS`.
fn action_state_to_todo_status(state: ActionState) -> TodoStatus {
    match state {
        ActionState::NotStarted | ActionState::BlockedOrAwaiting => TodoStatus::NeedsAction,
        ActionState::InProgress => TodoStatus::InProcess,
        ActionState::Completed => TodoStatus::Completed,
        ActionState::Cancelled => TodoStatus::Cancelled,
    }
}

/// Convert one [`Action`] to a standalone VTODO projection.
///
/// The Action UUID is the VTODO UID. VTODO needs no DTSTART, so an unscheduled
/// action still has a calendar representation; its window is not synchronized
/// (Decision 51), so no `DUE` is written.
/// Recurrence remains exclusively a [`Plan`] concern and is never emitted here.
pub fn action_to_vtodo(action: &Action) -> Todo {
    action_to_vtodo_in(action, None)
}

/// [`action_to_vtodo`] with an unzoned time written in the sync host's zone.
pub(crate) fn action_to_vtodo_in(action: &Action, host: Option<&str>) -> Todo {
    let mut todo = Todo::new();
    todo.uid(&action.id.to_string());
    todo.summary(&action.name);
    todo.status(action_state_to_todo_status(action.state));

    if action.state == ActionState::BlockedOrAwaiting {
        todo.add_property("X-CLEARHEAD-STATUS", "blocked");
    }
    set_start(&mut todo, action.planned.as_ref(), host);
    set_todo_end(
        &mut todo,
        planned_start(action.planned.as_ref()),
        planned_end(action.planned.as_ref()),
    );
    if let Some(desc) = &action.description {
        todo.description(desc);
    }
    if action.state == ActionState::Completed
        && let Some(completed_at) = action.completed_at
    {
        todo.completed(completed_at.at().with_timezone(&Utc));
    }
    if let Some(priority) = action.priority {
        todo.priority(priority);
    }
    if let Some(contexts) = &action.contexts {
        for context in contexts {
            todo.add_multi_property("CATEGORIES", context);
        }
    }

    todo.done()
}

/// Convert a slice of [`Action`]s to an iCalendar string.
///
/// Every action produces a VTODO, including unscheduled actions. Pass
/// `open_only = true` to exclude `Completed` and `Cancelled` actions.
pub fn actions_to_icalendar(actions: &[Action], open_only: bool) -> String {
    let mut calendar = Calendar::new()
        .name("ClearHead Actions")
        .description("Actions exported from ClearHead")
        .done();

    for action in actions {
        if open_only
            && matches!(
                action.state,
                ActionState::Completed | ActionState::Cancelled
            )
        {
            continue;
        }
        calendar.push(action_to_vtodo(action));
    }

    calendar.to_string()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::domain::time::{Bound, Due};
    use std::io::Write;
    use tempfile::NamedTempFile;

    fn write_ics(content: &str) -> NamedTempFile {
        let mut f = NamedTempFile::new().unwrap();
        f.write_all(content.as_bytes()).unwrap();
        f
    }

    fn parse_ics_file(path: &Path) -> Result<Vec<ICSPlan>, WorkspaceError> {
        parse_ics(&std::fs::read_to_string(path)?, path)
    }

    #[test]
    fn parse_description_directives_cases() {
        // template only
        let (tpl, desc) = parse_description_directives("template: weekly-review\nSome notes");
        assert_eq!(tpl.as_deref(), Some("weekly-review"));
        assert_eq!(desc.as_deref(), Some("Some notes"));

        // template only, no body
        let (tpl, desc) = parse_description_directives("template: weekly-review");
        assert_eq!(tpl.as_deref(), Some("weekly-review"));
        assert!(desc.is_none());

        // a retired `upcoming:` directive is no longer special — it degrades to body text
        let (tpl, desc) = parse_description_directives("upcoming: 3");
        assert!(tpl.is_none());
        assert_eq!(desc.as_deref(), Some("upcoming: 3"));

        // no directives — whole string is body
        let (tpl, desc) = parse_description_directives("No template here");
        assert!(tpl.is_none());
        assert_eq!(desc.as_deref(), Some("No template here"));

        // empty template value falls through to body
        let (tpl, desc) = parse_description_directives("template: ");
        assert!(tpl.is_none());
        // "template: " line is consumed as a directive attempt but template is None;
        // nothing left for body
        assert!(desc.is_none());
    }

    #[test]
    fn parses_one_off_vevent_as_plan() {
        let f = write_ics(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\n\
             UID:focus@example.com\r\nSUMMARY:Focus block\r\n\
             DTSTART:20260504T090000Z\r\nDTEND:20260504T100000Z\r\n\
             END:VEVENT\r\nEND:VCALENDAR\r\n",
        );
        let plans = parse_ics_file(f.path()).unwrap();
        assert_eq!(plans.len(), 1);
        assert_eq!(plans[0].plan.name, "Focus block");
        assert!(plans[0].plan.recurrence.is_none());
        assert_eq!(
            plans[0].plan.external_id.as_deref(),
            Some("focus@example.com")
        );
    }

    #[test]
    fn parses_one_off_vtodo_as_plan() {
        let plans = parse_ics(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\n\
             UID:focus@example.com\r\nSUMMARY:Focus block\r\n\
             DTSTART:20260504T090000Z\r\nDUE:20260504T100000Z\r\n\
             END:VTODO\r\nEND:VCALENDAR\r\n",
            Path::new("focus.ics"),
        )
        .unwrap();
        assert_eq!(plans.len(), 1);
        assert_eq!(plans[0].component_kind, PlanComponentKind::VTodo);
        assert!(plans[0].plan.recurrence.is_none());
    }

    #[test]
    fn duplicate_and_mixed_plan_components_are_diagnosed() {
        let duplicate = parse_ics(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\n\
             BEGIN:VEVENT\r\nUID:focus@example.com\r\nSUMMARY:One\r\n\
             DTSTART:20260504T090000Z\r\nEND:VEVENT\r\n\
             BEGIN:VTODO\r\nUID:focus@example.com\r\nSUMMARY:Two\r\n\
             DTSTART:20260504T090000Z\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            Path::new("mixed.ics"),
        )
        .unwrap_err();
        let message = duplicate.to_string();
        assert!(message.contains("mixed.ics"));
        assert!(message.contains("focus@example.com"));
        assert!(message.contains("vevent"));
        assert!(message.contains("vtodo"));

        let mismatched_override = parse_ics(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\n\
             BEGIN:VEVENT\r\nUID:focus@example.com\r\nSUMMARY:One\r\n\
             DTSTART:20260504T090000Z\r\nRRULE:FREQ=DAILY\r\nEND:VEVENT\r\n\
             BEGIN:VTODO\r\nUID:focus@example.com\r\nSUMMARY:One\r\n\
             RECURRENCE-ID:20260505T090000Z\r\nDTSTART:20260505T100000Z\r\n\
             END:VTODO\r\nEND:VCALENDAR\r\n",
            Path::new("mixed-override.ics"),
        )
        .unwrap_err();
        assert!(
            mismatched_override
                .to_string()
                .contains("mixes vtodo override")
        );
    }

    #[test]
    fn a_recurring_vevent_and_its_override_parse_as_one_plan() {
        let f = write_ics(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\n\
             UID:focus@example.com\r\nSUMMARY:Focus block\r\n\
             DTSTART:20260504T090000Z\r\nRRULE:FREQ=DAILY\r\nEND:VEVENT\r\n\
             BEGIN:VEVENT\r\nUID:focus@example.com\r\nSUMMARY:Focus block\r\n\
             RECURRENCE-ID:20260505T090000Z\r\nDTSTART:20260505T110000Z\r\n\
             DTEND:20260505T120000Z\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n",
        );
        let plans = parse_ics_file(f.path()).unwrap();
        assert_eq!(plans.len(), 1, "the override is not a second Plan");
        assert!(plans[0].plan.recurrence.is_some());
    }

    // -------------------------------------------------------------------------
    // Export direction
    // -------------------------------------------------------------------------

    use crate::domain::{Action, ActionState};
    use chrono::Timelike;

    fn scheduled_action(name: &str, state: ActionState) -> Action {
        Action {
            id: Uuid::new_v4(),
            name: name.to_string(),
            state,
            planned: crate::domain::time::with_planned_start(
                None,
                Some(Local.with_ymd_and_hms(2026, 6, 1, 9, 0, 0).unwrap()),
            ),
            ..Default::default()
        }
    }

    #[test]
    fn parse_standalone_vtodo_fields_and_iana_timezone() {
        let id = Uuid::new_v4();
        let f = write_ics(&format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{id}\r\nSUMMARY:Edited elsewhere\r\nDESCRIPTION:portable task\r\nSTATUS:COMPLETED\r\nPRIORITY:8\r\nCATEGORIES:home,deep\\,focus\r\nCATEGORIES:errands\r\nDTSTART;TZID=America/New_York:20260427T100000\r\nDUE;VALUE=DATE:20260428\r\nCOMPLETED:20260427T150000Z\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"
        ));
        let plans = parse_ics_file(f.path()).unwrap();
        assert_eq!(plans.len(), 1);
        assert_eq!(
            plans[0].plan.external_id.as_deref(),
            Some(id.to_string().as_str())
        );
        assert_eq!(plans[0].plan.description.as_deref(), Some("portable task"));
        let task = plans[0].task_fields.as_ref().unwrap();
        assert_eq!(task.state, ActionState::Completed);
        assert_eq!(task.priority, Some(8));
        assert_eq!(
            task.contexts.as_deref(),
            Some(
                [
                    "deep".into(),
                    "errands".into(),
                    "focus".into(),
                    "home".into()
                ]
                .as_slice()
            )
        );
        assert_eq!(
            plans[0].plan.dtstart.unwrap().with_timezone(&Utc).hour(),
            14
        );
        assert!(
            plans[0].schedule_end.is_none(),
            "a VTODO's DUE is a deadline, not read"
        );
        assert!(task.completed_at.is_some());

        assert!(plans[0].plan.recurrence.is_none());
        assert_eq!(plans[0].component_kind, PlanComponentKind::VTodo);
    }

    #[test]
    fn recurring_vtodo_is_a_plan_not_an_action() {
        let f = write_ics(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:weekly\r\nSUMMARY:Weekly\r\nDTSTART:20260427T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
        );
        let plans = parse_ics_file(f.path()).unwrap();
        assert_eq!(plans.len(), 1);
        assert!(plans[0].plan.recurrence.is_some());
    }

    #[test]
    fn action_to_vtodo_represents_unscheduled_action() {
        let action = Action {
            id: Uuid::new_v4(),
            name: "Unscheduled".to_string(),
            ..Default::default()
        };
        let todo = action_to_vtodo(&action).to_string();
        assert!(todo.contains("BEGIN:VTODO"));
        assert!(!todo.contains("DTSTART"));
        assert!(!todo.contains("DUE"));
    }

    #[test]
    fn action_to_vtodo_maps_identity_and_content() {
        let due = Local.with_ymd_and_hms(2026, 6, 2, 17, 0, 0).unwrap();
        let mut action = scheduled_action("Write spec", ActionState::InProgress);
        action.description = Some("Describe the simpler projection".into());
        action.due_date = Some(Due::by(Bound::minute(due)));
        let start = crate::domain::time::planned_start(action.planned.as_ref());
        action.planned = crate::domain::time::with_planned_end(
            action.planned,
            start.map(|s| s + chrono::Duration::minutes(90)),
        );
        action.priority = Some(2);
        action.contexts = Some(vec!["work".into(), "writing".into()]);

        let todo = action_to_vtodo(&action).to_string();
        assert!(todo.contains(&format!("UID:{}", action.id)));
        assert!(todo.contains("SUMMARY:Write spec"));
        assert!(todo.contains("DESCRIPTION:Describe the simpler projection"));
        assert!(todo.contains("STATUS:IN-PROCESS"));
        assert!(todo.contains("DTSTART"));
        assert!(todo.contains("DURATION:PT5400S"), "the block's end: {todo}");
        assert!(!todo.contains("DUE"), "the window is not synchronized");
        assert!(todo.contains("PRIORITY:2"));
        assert!(todo.contains("CATEGORIES:work"));
        assert!(todo.contains("CATEGORIES:writing"));
        assert!(!todo.contains("RRULE"));
    }

    #[test]
    fn action_to_vtodo_preserves_blocked_state_extension() {
        let action = scheduled_action("Waiting", ActionState::BlockedOrAwaiting);
        let todo = action_to_vtodo(&action).to_string();
        assert!(todo.contains("STATUS:NEEDS-ACTION"));
        assert!(todo.contains("X-CLEARHEAD-STATUS:blocked"));
    }

    #[test]
    fn action_to_vtodo_maps_completion() {
        let completed_at = Local.with_ymd_and_hms(2026, 6, 1, 10, 0, 0).unwrap();
        let mut action = scheduled_action("Done", ActionState::Completed);
        action.completed_at = Some(crate::domain::time::Bound::minute(completed_at));
        let todo = action_to_vtodo(&action).to_string();
        assert!(todo.contains("STATUS:COMPLETED"));
        assert!(todo.contains("COMPLETED:"));
    }

    #[test]
    fn plan_serialization_preserves_uid_rrule_directives_and_round_trips() {
        let dtstart = Utc
            .with_ymd_and_hms(2026, 8, 10, 14, 30, 0)
            .unwrap()
            .with_timezone(&Local);
        let plan = Plan {
            id: plan_id_from_ics_uid("weekly@example.com"),
            name: "Weekly Review".to_string(),
            description: Some("Review open commitments".to_string()),
            recurrence: Recurrence::from_rrule_str("FREQ=WEEKLY;COUNT=3"),
            external_id: Some("weekly@example.com".to_string()),
            template_name: Some("weekly-review".to_string()),
            dtstart: Some(dtstart),
            ..Default::default()
        };

        let component = plan_to_vtodo(&plan).to_string();
        assert!(component.contains("UID:weekly@example.com"));
        assert!(component.contains("SUMMARY:Weekly Review"));
        assert!(component.contains("RRULE:FREQ=WEEKLY;COUNT=3"));
        assert!(!component.contains("RRULE:R:"));

        let calendar = plans_to_icalendar(std::slice::from_ref(&plan));
        assert!(calendar.contains("X-WR-CALNAME:ClearHead Plans"));
        let file = write_ics(&calendar);
        let parsed = parse_ics_file(file.path()).unwrap();
        assert_eq!(parsed.len(), 1);
        let round_trip = &parsed[0].plan;
        assert_eq!(round_trip.id, plan.id);
        assert_eq!(round_trip.external_id, plan.external_id);
        assert_eq!(round_trip.name, plan.name);
        assert_eq!(round_trip.description, plan.description);
        assert_eq!(round_trip.template_name, plan.template_name);
        assert_eq!(round_trip.recurrence, plan.recurrence);
        assert_eq!(
            round_trip.dtstart.map(|value| value.timestamp()),
            plan.dtstart.map(|value| value.timestamp())
        );
    }

    #[test]
    fn vevent_plan_serialization_is_the_configurable_default_shape() {
        let plan = Plan {
            id: plan_id_from_ics_uid("focus@example.com"),
            name: "Focus block".to_string(),
            recurrence: Recurrence::from_rrule_str("FREQ=WEEKLY"),
            external_id: Some("focus@example.com".to_string()),
            dtstart: Some(
                Utc.with_ymd_and_hms(2026, 8, 10, 14, 30, 0)
                    .unwrap()
                    .with_timezone(&Local),
            ),
            ..Default::default()
        };

        let calendar = plans_to_icalendar_with_component(
            std::slice::from_ref(&plan),
            PlanComponentKind::VEvent,
        );
        assert!(calendar.contains("BEGIN:VEVENT"));
        assert!(!calendar.contains("BEGIN:VTODO"));
        let parsed = parse_ics(&calendar, Path::new("focus.ics")).unwrap();
        assert_eq!(parsed.len(), 1);
        assert_eq!(parsed[0].plan.external_id, plan.external_id);
        assert_eq!(parsed[0].plan.recurrence, plan.recurrence);
    }

    #[test]
    fn vevent_plan_patch_preserves_vendor_properties_and_alarms() {
        let source = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nX-WR-CALNAME:Foreign\r\nBEGIN:VEVENT\r\nUID:focus@example.com\r\nSUMMARY:Old\r\nDTSTART:20260810T143000Z\r\nRRULE:FREQ=WEEKLY\r\nX-VENDOR-KEEP:yes\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT15M\r\nDESCRIPTION:Reminder\r\nEND:VALARM\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";
        let mut plan = parse_ics(source, Path::new("focus.ics")).unwrap()[0]
            .plan
            .clone();
        plan.name = "Updated".into();

        let rendered =
            render_plan_resource_with_component(Some(source), &plan, PlanComponentKind::VEvent)
                .unwrap();

        assert!(rendered.contains("SUMMARY:Updated"));
        assert!(rendered.contains("X-VENDOR-KEEP:yes"));
        assert!(rendered.contains("BEGIN:VALARM"));
        assert!(rendered.contains("TRIGGER:-PT15M"));
        assert!(rendered.contains("X-WR-CALNAME:Foreign"));
    }

    #[test]
    fn plan_resource_patch_converts_legacy_vtodo_to_configured_vevent() {
        let source = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nX-WR-CALNAME:Foreign\r\nBEGIN:VTODO\r\nUID:weekly@example.com\r\nSUMMARY:Old\r\nDTSTART:20260810T143000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";
        let mut plan = parse_ics(source, Path::new("weekly.ics")).unwrap()[0]
            .plan
            .clone();
        plan.name = "Updated".into();

        let rendered =
            render_plan_resource_with_component(Some(source), &plan, PlanComponentKind::VEvent)
                .unwrap();

        assert!(rendered.contains("BEGIN:VEVENT"));
        assert!(!rendered.contains("BEGIN:VTODO"));
        assert!(rendered.contains("SUMMARY:Updated"));
        assert!(rendered.contains("X-WR-CALNAME:Foreign"));
    }

    #[test]
    fn codec_conversion_moves_master_and_overrides_as_one_identity() {
        let source = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:weekly@example.com\r\nSUMMARY:Old\r\nDTSTART:20260810T143000Z\r\nDURATION:PT1H\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nBEGIN:VTODO\r\nUID:weekly@example.com\r\nSUMMARY:Old\r\nRECURRENCE-ID:20260817T143000Z\r\nDTSTART:20260817T163000Z\r\nDURATION:PT1H\r\nSTATUS:COMPLETED\r\nX-VENDOR-KEEP:yes\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT15M\r\nDESCRIPTION:Reminder\r\nEND:VALARM\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";
        let plan = parse_ics(source, Path::new("weekly.ics")).unwrap()[0]
            .plan
            .clone();

        let rendered =
            render_plan_resource_with_component(Some(source), &plan, PlanComponentKind::VEvent)
                .unwrap();

        assert_eq!(rendered.matches("BEGIN:VEVENT").count(), 2);
        assert!(!rendered.contains("BEGIN:VTODO"));
        assert!(rendered.contains("RECURRENCE-ID:20260817T143000Z"));
        assert_eq!(
            rendered.matches("DURATION:PT1H").count(),
            2,
            "the block end moves verbatim"
        );
        assert!(!rendered.contains("STATUS:COMPLETED"));
        assert!(rendered.contains("X-VENDOR-KEEP:yes"));
        assert!(rendered.contains("BEGIN:VALARM"));
        let parsed = parse_ics(&rendered, Path::new("weekly.ics")).unwrap();
        assert_eq!(parsed.len(), 1);
        assert_eq!(parsed[0].component_kind, PlanComponentKind::VEvent);
    }

    #[test]
    fn codec_conversion_preserves_temporal_value_types_and_frames() {
        let source = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:tzid@example.com\r\nSUMMARY:Wall clock\r\nDTSTART;TZID=America/New_York:20260420T100000\r\nDURATION:PT1H\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";
        let plan = parse_ics(source, Path::new("tzid.ics")).unwrap()[0]
            .plan
            .clone();

        let rendered =
            render_plan_resource_with_component(Some(source), &plan, PlanComponentKind::VEvent)
                .unwrap();

        assert!(rendered.contains("BEGIN:VEVENT"));
        assert!(rendered.contains("DTSTART;TZID=America/New_York:20260420T100000"));
        assert!(rendered.contains("DURATION:PT1H"));
        assert!(!rendered.contains("DTSTART:20260420T140000Z"));

        let back = render_plan_resource_with_component(
            Some(&rendered),
            &parse_ics(&rendered, Path::new("tzid.ics")).unwrap()[0]
                .plan
                .clone(),
            PlanComponentKind::VTodo,
        )
        .unwrap();
        assert!(back.contains("DTSTART;TZID=America/New_York:20260420T100000"));
        assert!(back.contains("DURATION:PT1H"));
    }

    #[test]
    fn an_end_equal_to_the_start_is_no_end() {
        // RFC 5545 3.6.1: an event with a DATE-TIME DTSTART and no DTEND ends
        // at its start, so a DTEND equal to DTSTART says the same thing.
        let source = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:01951111-0000-7000-8000-0000000000a1\r\nSUMMARY:Call\r\nDTSTART:20370105T090000\r\nDTEND:20370105T090000\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";
        let plan = &parse_ics(source, Path::new("call.ics")).unwrap()[0];
        assert_eq!(plan.schedule_end, None);
        assert_eq!(plan.planned.as_ref().and_then(|planned| planned.end), None);
    }

    #[test]
    fn codec_conversion_never_turns_a_deadline_into_a_block_end() {
        let todo = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:due@example.com\r\nSUMMARY:Task\r\nDTSTART:20260420T140000Z\r\nDUE:20260421T170000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";
        let plan = parse_ics(todo, Path::new("due.ics")).unwrap()[0]
            .plan
            .clone();
        let event =
            render_plan_resource_with_component(Some(todo), &plan, PlanComponentKind::VEvent)
                .unwrap();
        assert!(
            !event.contains("DUE"),
            "a deadline has no VEVENT form: {event}"
        );
        assert!(
            !event.contains("DTEND"),
            "and is never a block end: {event}"
        );

        let event = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:block@example.com\r\nSUMMARY:Block\r\nDTSTART:20260420T140000Z\r\nDTEND:20260420T150000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";
        let plan = parse_ics(event, Path::new("block.ics")).unwrap()[0]
            .plan
            .clone();
        let todo =
            render_plan_resource_with_component(Some(event), &plan, PlanComponentKind::VTodo)
                .unwrap();
        assert!(
            todo.contains("DURATION:PT3600S"),
            "a VTODO carries the end as DURATION: {todo}"
        );
        assert!(!todo.contains("DTEND") && !todo.contains("DUE"));
    }

    #[test]
    fn plan_resource_patch_preserves_vendor_properties_and_alarms() {
        let source = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nX-WR-CALNAME:Foreign\r\nBEGIN:VTODO\r\nUID:weekly@example.com\r\nSUMMARY:Old\r\nDTSTART:20260810T143000Z\r\nRRULE:FREQ=WEEKLY\r\nX-VENDOR-KEEP:yes\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT15M\r\nDESCRIPTION:Reminder\r\nEND:VALARM\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";
        let mut plan = parse_ics(source, Path::new("weekly.ics")).unwrap()[0]
            .plan
            .clone();
        plan.name = "Updated".into();
        plan.description = Some("Owned description".into());

        let rendered = render_plan_resource(Some(source), &plan).unwrap();

        assert!(rendered.contains("SUMMARY:Updated"));
        assert!(rendered.contains("DESCRIPTION:Owned description"));
        assert!(rendered.contains("X-VENDOR-KEEP:yes"));
        assert!(rendered.contains("BEGIN:VALARM"));
        assert!(rendered.contains("TRIGGER:-PT15M"));
        assert!(rendered.contains("X-WR-CALNAME:Foreign"));
    }

    #[test]
    fn plan_without_external_uid_serializes_its_domain_uuid() {
        let plan = Plan {
            name: "Fallback identity".to_string(),
            recurrence: Recurrence::from_rrule_str("FREQ=DAILY"),
            ..Default::default()
        };
        let calendar = plans_to_icalendar(std::slice::from_ref(&plan));
        assert!(calendar.contains(&format!("UID:{}", plan.id)));
    }

    #[test]
    fn actions_to_icalendar_empty_slice_produces_valid_vcalendar() {
        let ics = actions_to_icalendar(&[], false);
        assert!(ics.contains("BEGIN:VCALENDAR"));
        assert!(!ics.contains("BEGIN:VTODO"));
    }

    #[test]
    fn actions_to_icalendar_includes_unscheduled_actions() {
        let unscheduled = Action {
            id: Uuid::new_v4(),
            name: "No date".to_string(),
            ..Default::default()
        };
        let ics = actions_to_icalendar(&[unscheduled], false);
        assert!(ics.contains("BEGIN:VTODO"));
    }

    #[test]
    fn actions_to_icalendar_includes_each_action() {
        let a = scheduled_action("First", ActionState::NotStarted);
        let b = scheduled_action("Second", ActionState::InProgress);
        let ics = actions_to_icalendar(&[a, b], false);
        assert_eq!(ics.matches("BEGIN:VTODO").count(), 2);
    }

    #[test]
    fn actions_to_icalendar_open_only_excludes_terminal_states() {
        let open = scheduled_action("Open task", ActionState::NotStarted);
        let completed = scheduled_action("Done", ActionState::Completed);
        let cancelled = scheduled_action("Dropped", ActionState::Cancelled);
        let ics = actions_to_icalendar(&[open, completed, cancelled], true);
        assert_eq!(ics.matches("BEGIN:VTODO").count(), 1);
        assert!(ics.contains("Open task"));
    }
}
