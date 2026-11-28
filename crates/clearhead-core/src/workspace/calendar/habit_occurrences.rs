//! Native occurrence addresses and retained calendar edits.

use std::collections::BTreeMap;

use icalendar::{Calendar, Component, Event};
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
