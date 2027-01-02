//! Native occurrence addresses and retained calendar edits.

use std::collections::{BTreeMap, HashMap};

use chrono::{Local, NaiveDateTime, TimeZone};
use icalendar::{Calendar, CalendarComponent, Component, Event, Property};
use uuid::Uuid;

use crate::domain::Action;
use crate::domain::habit_slots::{SlotFrame, SlotKey, canonical_slot};
use crate::domain::time::{Bound, Precision};

use super::habit_fields::SeriesBlock;
use super::habit_time::read_bound;

/// Whether a series start is in the sync host's zone (Decision 77): a time
/// without a zone, or one in `host`, the host's IANA zone.
pub(super) fn in_host_zone(start: &Property, host: Option<&str>) -> bool {
    let tzid = start.params().get("TZID").map(|tzid| tzid.value());
    !start.value().ends_with('Z')
        && start
            .params()
            .get("VALUE")
            .is_none_or(|kind| kind.value() != "DATE")
        && (tzid.is_none() || tzid == host)
}

/// Whether the series `uid` in `calendar` is in the host's zone, read from
/// its master's DTSTART.
pub(super) fn series_in_host_zone(
    calendar: &Calendar,
    uid: Option<&str>,
    host: Option<&str>,
) -> bool {
    calendar
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .find(|event| event.get_uid() == uid && event.property_value("RECURRENCE-ID").is_none())
        .and_then(|master| master.properties().get("DTSTART"))
        .is_some_and(|start| in_host_zone(start, host))
}

/// A zoned calendar time as the host's wall time at that moment, without a
/// zone (Decision 77). Dates and times without a zone are unchanged.
fn into_host_zone(bound: Bound) -> Bound {
    match bound.offset {
        Some(offset) if bound.precision != Precision::Day => bound
            .local
            .checked_sub_offset(offset)
            .map(|utc| Bound {
                local: Local.from_utc_datetime(&utc).naive_local(),
                offset: None,
                ..bound
            })
            .unwrap_or(bound),
        _ => bound,
    }
}

/// Whether a Habit is in the host's zone: written with a time and neither an
/// offset nor a zone of its own (Decisions 77 and 81).
pub(super) fn host_zoned(habit: &crate::domain::Habit) -> bool {
    habit.definition.planned.is_some_and(|p| {
        p.start.precision != Precision::Day && p.start.offset.is_none() && p.start.zone.is_none()
    })
}

/// The canonical key of the slot an override's RECURRENCE-ID names. For a
/// series in the host's zone (`host_zoned`), a zoned RECURRENCE-ID names the
/// slot at that moment in the host's zone (Decision 77).
pub(super) fn slot_key(
    calendar: &Calendar,
    event: &Event,
    host_zoned: bool,
) -> Result<SlotKey, String> {
    let property = event
        .properties()
        .get("RECURRENCE-ID")
        .ok_or("missing RECURRENCE-ID")?;
    let mut bound = read_bound(calendar, property)?;
    if host_zoned {
        bound = into_host_zone(bound);
    }
    let (frame, value) = match (bound.precision, bound.offset) {
        (Precision::Day, _) => (SlotFrame::Date, bound.local.format("%Y-%m-%d").to_string()),
        (_, None) => (
            SlotFrame::Floating,
            bound.local.format("%Y-%m-%dT%H:%M:%S").to_string(),
        ),
        (_, Some(offset)) => (
            SlotFrame::UtcOffset,
            format!("{}{}", bound.local.format("%Y-%m-%dT%H:%M:%S"), offset),
        ),
    };
    canonical_slot(frame, &value).map(|slot| slot.key)
}

/// The inverse of `slot_key`: the RECURRENCE-ID naming an original slot, in
/// the form of the master's DTSTART (RFC 5545 3.8.4.4).
pub(super) fn recurrence_id(
    calendar: &Calendar,
    master: &Event,
    key: &str,
) -> Result<Property, String> {
    let start = master
        .properties()
        .get("DTSTART")
        .ok_or("missing calendar DTSTART")?;
    let (prefix, slot) = key.split_once(':').ok_or("invalid slot key")?;
    let compact = |text: &str| text.replace(['-', ':'], "");
    let value = match (prefix, start.params().get("TZID")) {
        ("D" | "F", _) | ("U", None) => compact(slot),
        ("U", Some(tzid)) => {
            let utc = NaiveDateTime::parse_from_str(slot, "%Y-%m-%dT%H:%M:%SZ")
                .map_err(|_| format!("unsupported slot {key}"))?;
            let wall = match tzid.value().parse::<chrono_tz::Tz>() {
                Ok(zone) => zone.from_utc_datetime(&utc).naive_local(),
                // A ClearHead fixed-offset zone has one offset throughout.
                Err(_) => read_bound(calendar, start)?
                    .offset
                    .and_then(|offset| utc.checked_add_offset(offset))
                    .ok_or("zoned DTSTART without an offset")?,
            };
            wall.format("%Y%m%dT%H%M%S").to_string()
        }
        _ => return Err(format!("invalid slot key {key}")),
    };
    let mut property = Property::new("RECURRENCE-ID", value);
    for parameter in start.params().values() {
        property.append_parameter(parameter.clone());
    }
    // A zone whose offset changes between DTSTART and the slot names another
    // instant; hold it rather than write an override for the wrong slot.
    let mut probe = Event::new();
    probe.append_property(property.clone());
    // An F: key is a time without a zone: the series is in the host's zone.
    if slot_key(calendar, &probe, key.starts_with("F:"))?.as_str() != key {
        return Err(format!("cannot name slot {key} in the series' time zone"));
    }
    Ok(property)
}

/// Apply an override's fields to its occurrence. For a series in the host's
/// zone (`host_zoned`), a zoned block comes in as host-zone time (Decision 77).
pub(super) fn overlay(
    calendar: &Calendar,
    event: &Event,
    action: &mut Action,
    host_zoned: bool,
) -> Result<(), String> {
    if let Some(title) = event.get_summary() {
        if title.trim().is_empty() || title.trim() != title || title.contains(['\r', '\n']) {
            return Err("calendar SUMMARY is not a single native Action name".into());
        }
        action.name = title.to_owned();
    }
    if let Some(body) = event.get_description() {
        action.description = Some(body.to_owned());
    }
    if event.property_value("DTSTART").is_some() {
        let peer = SeriesBlock::peer(calendar, event, None)?;
        // A time whose text names a zone stays in it, whatever zone the
        // calendar now shows (Decision 81).
        let peer = match action.planned {
            Some(text) => peer.in_zone_of(&SeriesBlock::from_planned(text, None, None), None),
            None => peer,
        };
        let mut planned = peer.planned;
        if host_zoned {
            planned.start = into_host_zone(planned.start);
            planned.end = planned.end.map(into_host_zone);
        }
        action.planned = Some(planned);
    } else if event.property_value("DTEND").is_some() || event.property_value("DURATION").is_some()
    {
        return Err("an occurrence block edit needs DTSTART".into());
    }
    Ok(())
}

/// Apply a retained edit to a newly stamped root, never to its template steps.
/// The original native lineage remains unchanged even when DTSTART moves.
/// Apply the calendar edit waiting for this occurrence's slot and remove it
/// from the Habit's facts: once the occurrence exists, it carries the edit.
pub fn take_pending_override(
    action: &mut Action,
    habits: Option<&mut serde_json::Value>,
) -> Result<(), String> {
    let Some(lineage) = action.native_occurrence.clone() else {
        return Ok(());
    };
    let Some(facts) = habits.and_then(|h| h.get_mut(lineage.habit_id.to_string())) else {
        return Ok(());
    };
    // An F: slot is a time without a zone: the series is in the host's zone.
    let host_zoned = lineage.occurrence_key.starts_with("F:");
    let mut pending = facts_pending(Some(facts))?;
    let Some(source) = pending.remove(&lineage.occurrence_key) else {
        return Ok(());
    };
    let facts = facts
        .as_object_mut()
        .ok_or("invalid Habit sidecar: expected an object")?;
    if pending.is_empty() {
        facts.remove("pending_overrides");
    } else {
        facts.insert("pending_overrides".into(), serde_json::json!(pending));
    }
    let calendar: Calendar = source.parse()?;
    let event = calendar
        .components
        .iter()
        .find_map(|component| component.as_event())
        .ok_or("pending occurrence override has no VEVENT")?;
    if slot_key(&calendar, event, host_zoned)?.as_str() != lineage.occurrence_key {
        return Err("pending occurrence override has a different original slot".into());
    }
    overlay(&calendar, event, action, host_zoned)
}

/// Where each waiting edit that moves an occurrence puts its start, by the
/// slot it waits for, as stamping would apply it. An edit that does not move
/// the occurrence, or does not read, leaves the slot's own arrival; stamping
/// reports one that does not read.
pub fn moved_starts(
    habits: Option<&serde_json::Value>,
    id: Uuid,
) -> Result<HashMap<SlotKey, Bound>, String> {
    let mut moved = HashMap::new();
    for (key, source) in pending_overrides(habits, id)? {
        let Ok(calendar) = source.parse::<Calendar>() else {
            continue;
        };
        let Some(event) = calendar.components.iter().find_map(|c| c.as_event()) else {
            continue;
        };
        if event.property_value("DTSTART").is_none() {
            continue;
        }
        let (Ok(slot), Ok(block)) = (
            key.parse::<SlotKey>(),
            SeriesBlock::peer(&calendar, event, None),
        ) else {
            continue;
        };
        let start = block.planned.start;
        let host_zoned = key.starts_with("F:");
        moved.insert(
            slot,
            if host_zoned {
                into_host_zone(start)
            } else {
                start
            },
        );
    }
    Ok(moved)
}

pub fn pending_overrides(
    habits: Option<&serde_json::Value>,
    id: Uuid,
) -> Result<BTreeMap<String, String>, String> {
    facts_pending(habits.and_then(|habits| habits.get(id.to_string())))
}

fn facts_pending(facts: Option<&serde_json::Value>) -> Result<BTreeMap<String, String>, String> {
    facts
        .and_then(|facts| facts.get("pending_overrides"))
        .map(|value| {
            serde_json::from_value(value.clone())
                .map_err(|error| format!("invalid pending occurrence overrides: {error}"))
        })
        .transpose()
        .map(Option::unwrap_or_default)
}
