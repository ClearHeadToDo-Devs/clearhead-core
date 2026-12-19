//! Shared native/calendar representations of Habit series fields.

use icalendar::{Calendar, Component, Event, Property};
use serde::{Deserialize, Serialize};

use super::habit_projection::bound_property;
use super::habit_time::{fixed_tzid, read_bound};
use crate::domain::Habit;
use crate::domain::time::{Planned, Precision};

pub(super) fn facts(
    metadata: Option<&serde_json::Value>,
    id: uuid::Uuid,
) -> Result<Option<&serde_json::Value>, String> {
    let Some(metadata) = metadata else {
        return Ok(None);
    };
    let metadata = metadata
        .as_object()
        .ok_or("invalid habits sidecar: expected an object")?;
    let facts = metadata.get(&id.to_string());
    if let Some(facts) = facts {
        let facts = facts
            .as_object()
            .ok_or("invalid Habit sidecar: expected an object")?;
        if facts.get("frame").is_some_and(|frame| !frame.is_string()) {
            return Err("invalid Habit frame: expected a string".into());
        }
    }
    Ok(facts)
}

pub(super) fn description(habit: &Habit) -> Option<String> {
    match (
        habit.template.as_deref(),
        habit.definition.description.as_deref(),
    ) {
        (Some(template), Some(body)) => Some(format!("template: {template}\n\n{body}")),
        (Some(template), None) => Some(format!("template: {template}")),
        (None, body) => body.map(str::to_owned),
    }
}

pub(super) fn equivalent_descriptions(left: &Option<String>, right: &Option<String>) -> bool {
    use super::ics::parse_description_directives;
    parse_description_directives(left.as_deref().unwrap_or(""))
        == parse_description_directives(right.as_deref().unwrap_or(""))
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SeriesBlock {
    pub planned: Planned,
    pub frame: String,
}

impl SeriesBlock {
    /// The Habit's block as written. A time without a zone is in `host`, the
    /// sync host's IANA zone when it has a name (platform Decision 77).
    pub(super) fn local(
        habit: &Habit,
        facts: Option<&serde_json::Value>,
        host: Option<&str>,
    ) -> Self {
        Self::from_planned(
            habit.definition.planned.expect("validated Habit anchor"),
            facts,
            host,
        )
    }

    pub(super) fn from_planned(
        planned: Planned,
        facts: Option<&serde_json::Value>,
        host: Option<&str>,
    ) -> Self {
        let frame = facts
            .and_then(|facts| facts.get("frame"))
            .and_then(|v| v.as_str())
            .filter(|frame| {
                !matches!(*frame, "DATE" | "floating" | "UTC")
                    && !frame.starts_with("ClearHead-UTC")
            })
            .map(str::to_owned)
            .unwrap_or_else(|| match (planned.start.precision, planned.start.offset) {
                (Precision::Day, _) => "DATE".into(),
                (_, None) => host.unwrap_or("floating").into(),
                (_, Some(offset)) if offset.local_minus_utc() == 0 => "UTC".into(),
                (_, Some(offset)) => fixed_tzid(offset),
            });
        Self { planned, frame }
    }

    /// The calendar's block. A time in `host`, the sync host's zone, reads as
    /// a time without a zone, as the Habit writes it (platform Decision 77).
    pub(super) fn peer(
        calendar: &Calendar,
        event: &Event,
        host: Option<&str>,
    ) -> Result<Self, String> {
        let start = event
            .properties()
            .get("DTSTART")
            .ok_or("missing calendar DTSTART")?;
        if event.property_value("DURATION").is_some() {
            return Err("Habit series DURATION is not supported; use DTEND".into());
        }
        let planned = Planned {
            start: read_bound(calendar, start)?,
            end: event
                .properties()
                .get("DTEND")
                .map(|p| read_bound(calendar, p))
                .transpose()?,
        };
        let frame = start
            .params()
            .get("TZID")
            .map(|p| p.value().to_owned())
            .unwrap_or_else(|| {
                match (planned.start.precision, planned.start.offset) {
                    (Precision::Day, _) => "DATE",
                    (_, None) => "floating",
                    _ => "UTC",
                }
                .into()
            });
        if let Some(end) = planned.end {
            let end_property = &event.properties()["DTEND"];
            if (end.precision == Precision::Day) != (planned.start.precision == Precision::Day)
                || end.offset.is_some() != planned.start.offset.is_some()
                || end_property.params().get("TZID") != start.params().get("TZID")
            {
                return Err("DTEND must use the same time frame as DTSTART".into());
            }
        }
        // RFC 5545 3.6.1: a DATE-TIME DTSTART without DTEND ends at its start,
        // so an end equal to the start is no end.
        let planned = Planned {
            end: planned.end.filter(|end| {
                planned.start.precision == Precision::Day
                    || end.local != planned.start.local
                    || end.offset != planned.start.offset
            }),
            ..planned
        };
        let planned = if host == Some(frame.as_str()) {
            let unzoned = |bound: crate::domain::time::Bound| crate::domain::time::Bound {
                offset: None,
                ..bound
            };
            Planned {
                start: unzoned(planned.start),
                end: planned.end.map(unzoned),
            }
        } else {
            planned
        };
        Ok(Self { planned, frame })
    }

    /// The frame the Habit's own time is in, recorded in its facts: a block
    /// in the host's zone is a time without a zone (Decision 77).
    pub(super) fn habit_frame(&self) -> &str {
        if self.planned.start.offset.is_none()
            && self.planned.start.precision != Precision::Day
            && super::habit_time::iana_frame(&self.frame)
        {
            "floating"
        } else {
            &self.frame
        }
    }

    /// Whether `floating` is this block written floating, when this block is
    /// a time without a zone in the host's IANA zone (Decision 77).
    pub(super) fn is_host_zoned_form_of(&self, floating: &Self) -> bool {
        floating.frame == "floating"
            && super::habit_time::iana_frame(&self.frame)
            && self.planned.start.offset.is_none()
            && self.planned.start.precision != Precision::Day
            && Self {
                frame: "floating".into(),
                ..self.clone()
            }
            .equivalent(floating)
    }

    pub(super) fn equivalent(&self, other: &Self) -> bool {
        fn bound(left: crate::domain::time::Bound, right: crate::domain::time::Bound) -> bool {
            left.local == right.local
                && left.offset == right.offset
                && (left.precision == Precision::Day) == (right.precision == Precision::Day)
        }
        self.frame == other.frame
            && bound(self.planned.start, other.planned.start)
            && match (self.planned.end, other.planned.end) {
                (Some(left), Some(right)) => bound(left, right),
                (None, None) => true,
                _ => false,
            }
    }

    pub(super) fn properties(&self) -> Result<Vec<Property>, String> {
        if let Some(end) = self.planned.end
            && ((end.precision == Precision::Day)
                != (self.planned.start.precision == Precision::Day)
                || end.offset.is_some() != self.planned.start.offset.is_some())
        {
            return Err("DTEND must use the same time frame as DTSTART".into());
        }
        let tzid = (!matches!(self.frame.as_str(), "DATE" | "floating" | "UTC"))
            .then_some(self.frame.as_str());
        let mut properties = vec![bound_property("DTSTART", self.planned.start, tzid, false)?];
        if let Some(end) = self.planned.end {
            properties.push(bound_property("DTEND", end, tzid, true)?);
        }
        // A time without a zone in a named zone is that zone's wall time.
        if let Some(tzid) = tzid
            && self.planned.start.offset.is_some()
            && !self
                .planned
                .start
                .offset
                .is_some_and(|offset| tzid == fixed_tzid(offset))
        {
            let calendar = Calendar::new();
            for (property, native) in properties
                .iter()
                .zip(std::iter::once(self.planned.start).chain(self.planned.end))
            {
                let decoded = read_bound(&calendar, property)?;
                if decoded.local != native.local || decoded.offset != native.offset {
                    return Err(
                        "Habit block's written offset does not match its series zone".into(),
                    );
                }
            }
        }
        Ok(properties)
    }
}

#[derive(Debug, Default, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SeriesExceptions {
    #[serde(default)]
    pub exdate: Vec<String>,
    #[serde(default)]
    pub rdate: Vec<String>,
}

impl SeriesExceptions {
    pub(super) fn local(facts: Option<&serde_json::Value>) -> Result<Self, String> {
        let value = facts.cloned().unwrap_or_else(|| serde_json::json!({}));
        let facts: Self =
            serde_json::from_value(value).map_err(|e| format!("invalid Habit exceptions: {e}"))?;
        facts.properties()?;
        Ok(facts)
    }

    pub(super) fn peer(event: &Event) -> Result<Self, String> {
        let mut result = Self::default();
        for (key, target) in [("EXDATE", &mut result.exdate), ("RDATE", &mut result.rdate)] {
            for property in event
                .properties()
                .get(key)
                .into_iter()
                .chain(event.multi_properties().get(key).into_iter().flatten())
            {
                let line: String = property
                    .clone()
                    .try_into()
                    .map_err(|e: std::fmt::Error| e.to_string())?;
                target.push(icalendar::parser::unfold(&line).trim_end().to_owned());
            }
        }
        Ok(result)
    }

    pub(super) fn properties(&self) -> Result<Vec<Property>, String> {
        let mut properties = Vec::new();
        for (key, lines) in [("EXDATE", &self.exdate), ("RDATE", &self.rdate)] {
            for line in lines {
                let property: Property = icalendar::parser::unfold(line).parse()?;
                if property.key() != key {
                    return Err(format!("expected {key}, got {}", property.key()));
                }
                properties.push(property);
            }
        }
        Ok(properties)
    }

    pub(super) fn equivalent(&self, other: &Self) -> bool {
        fn normalized(facts: &SeriesExceptions) -> Option<Vec<String>> {
            let mut lines = Vec::new();
            for property in facts.properties().ok()? {
                for value in property.value().split(',') {
                    let mut single = Property::new(property.key(), value);
                    for parameter in property.params().values() {
                        single.append_parameter(parameter.clone());
                    }
                    let line: String = single.try_into().ok()?;
                    lines.push(line);
                }
            }
            lines.sort_unstable();
            lines.dedup();
            Some(lines)
        }
        normalized(self) == normalized(other)
    }
}
