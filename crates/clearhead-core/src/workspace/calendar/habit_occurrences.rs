//! Native occurrence addresses and retained calendar edits.

use std::collections::BTreeMap;

use chrono::{NaiveDateTime, TimeZone};
use icalendar::{Calendar, Component, Event, Property};
use uuid::Uuid;

use crate::domain::Action;
use crate::domain::habit_slots::{SlotFrame, SlotKey, canonical_slot};
use crate::domain::time::Precision;

use super::habit_fields::SeriesBlock;
use super::habit_time::read_bound;

pub(super) fn slot_key(calendar: &Calendar, event: &Event) -> Result<SlotKey, String> {
    let property = event
        .properties()
        .get("RECURRENCE-ID")
        .ok_or("missing RECURRENCE-ID")?;
    let bound = read_bound(calendar, property)?;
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
    if slot_key(calendar, &probe)?.as_str() != key {
        return Err(format!("cannot name slot {key} in the series' time zone"));
    }
    Ok(property)
}

pub(super) fn overlay(
    calendar: &Calendar,
    event: &Event,
    action: &mut Action,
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
        action.planned = Some(SeriesBlock::peer(calendar, event)?.planned);
    } else if event.property_value("DTEND").is_some() || event.property_value("DURATION").is_some()
    {
        return Err("an occurrence block edit needs DTSTART".into());
    }
    Ok(())
}

/// Apply a retained edit to a newly stamped root, never to its template steps.
/// The original native lineage remains unchanged even when DTSTART moves.
pub fn apply_pending_override(
    action: &mut Action,
    habits: Option<&serde_json::Value>,
) -> Result<(), String> {
    let Some(lineage) = &action.native_occurrence else {
        return Ok(());
    };
    let pending = pending_overrides(habits, lineage.habit_id)?;
    let Some(source) = pending.get(&lineage.occurrence_key) else {
        return Ok(());
    };
    let calendar: Calendar = source.parse()?;
    let event = calendar
        .components
        .iter()
        .find_map(|component| component.as_event())
        .ok_or("pending occurrence override has no VEVENT")?;
    if slot_key(&calendar, event)?.as_str() != lineage.occurrence_key {
        return Err("pending occurrence override has a different original slot".into());
    }
    overlay(&calendar, event, action)
}

pub fn pending_overrides(
    habits: Option<&serde_json::Value>,
    id: Uuid,
) -> Result<BTreeMap<String, String>, String> {
    habits
        .and_then(|habits| habits.get(id.to_string()))
        .and_then(|facts| facts.get("pending_overrides"))
        .map(|value| {
            serde_json::from_value(value.clone())
                .map_err(|error| format!("invalid pending occurrence overrides: {error}"))
        })
        .transpose()
        .map(Option::unwrap_or_default)
}
