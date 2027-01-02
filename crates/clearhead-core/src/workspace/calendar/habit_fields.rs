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
    /// The zone the end is in when it is not the start's: each end may name
    /// its own zone (Decision 81). `None` when both are in `frame`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub end_frame: Option<String>,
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
        // A zone written in the text is the series' own zone (Decision 81).
        let frame = planned
            .start
            .zone
            .map(|zone| zone.name().to_owned())
            .or_else(|| {
                facts
                    .and_then(|facts| facts.get("frame"))
                    .and_then(|v| v.as_str())
                    .filter(|frame| {
                        !matches!(*frame, "DATE" | "floating" | "UTC")
                            && !frame.starts_with("ClearHead-UTC")
                    })
                    .map(str::to_owned)
            })
            .unwrap_or_else(|| match (planned.start.precision, planned.start.offset) {
                (Precision::Day, _) => "DATE".into(),
                (_, None) => host.unwrap_or("floating").into(),
                (_, Some(offset)) if offset.local_minus_utc() == 0 => "UTC".into(),
                (_, Some(offset)) => fixed_tzid(offset),
            });
        let end_frame = planned
            .end
            .filter(|end| {
                end.precision != Precision::Day
                    && end.offset.is_none()
                    && (end.zone.is_some() || planned.start.zone.is_some())
            })
            .map(|end| {
                end.zone.map_or_else(
                    || host.unwrap_or("floating").to_owned(),
                    |z| z.name().to_owned(),
                )
            })
            .filter(|end_frame| *end_frame != frame);
        Self {
            planned,
            frame,
            end_frame,
        }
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
                || end_property.params().get("TZID").is_some()
                    != start.params().get("TZID").is_some()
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
        let end_frame = event
            .properties()
            .get("DTEND")
            .and_then(|end| end.params().get("TZID"))
            .map(|p| p.value().to_owned())
            .filter(|end_frame| *end_frame != frame);
        let planned = if host == Some(frame.as_str()) && end_frame.is_none() {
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
        Ok(Self {
            planned,
            frame,
            end_frame,
        })
    }

    /// The calendar's block read in the zone the Habit's text names: a moment
    /// the calendar holds in another zone, in UTC or floating (read in the
    /// host's zone) is converted to that zone, which stays (Decision 81).
    /// Dates, and a floating time with no host zone, are left as they are.
    pub(super) fn in_zone_of(self, local: &Self, host: Option<&str>) -> Self {
        use crate::domain::time::Bound;
        let (start_zone, end_zone) = (
            local.planned.start.zone,
            match local.planned.end {
                Some(end) => end.zone,
                None => local.planned.start.zone,
            },
        );
        if (start_zone.is_none() && end_zone.is_none())
            || self.planned.start.precision == Precision::Day
        {
            return self;
        }
        let host_zone: Option<chrono_tz::Tz> = host.and_then(|host| host.parse().ok());
        // A bound without a zone in the text is in the host's zone.
        let convert = |bound: Bound, target: Option<chrono_tz::Tz>| {
            let at = match (bound.offset, bound.zone, host_zone) {
                (None, None, Some(host)) => bound.at_in(&host).to_utc(),
                (None, None, None) => bound.at_in(&chrono::Local).to_utc(),
                _ => bound.at_in(&chrono::Utc),
            };
            let local = match target.or(host_zone) {
                Some(zone) => at.with_timezone(&zone).naive_local(),
                None => at.with_timezone(&chrono::Local).naive_local(),
            };
            Some(Bound {
                local,
                offset: None,
                zone: target,
                ..bound
            })
        };
        let converted = convert(self.planned.start, start_zone).and_then(|start| {
            let end = match self.planned.end {
                Some(end) => Some(convert(end, end_zone)?),
                None => None,
            };
            Some(Planned { start, end })
        });
        let Some(planned) = converted else {
            return self;
        };
        let frame = start_zone.map_or_else(|| host.unwrap_or("floating"), |z| z.name());
        let end_frame = planned
            .end
            .filter(|end| end.precision != Precision::Day)
            .map(|_| end_zone.map_or_else(|| host.unwrap_or("floating"), |z| z.name()))
            .filter(|end_frame| *end_frame != frame)
            .map(str::to_owned);
        Self {
            planned,
            frame: frame.to_owned(),
            end_frame,
        }
    }

    /// The frame the Habit's own time is in, recorded in its facts: a block
    /// in the host's zone is a time without a zone (Decision 77).
    pub(super) fn habit_frame(&self) -> &str {
        if self.planned.start.zone.is_none()
            && self.planned.start.offset.is_none()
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
        self.planned.start.zone.is_none()
            && floating.frame == "floating"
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
            && self.end_frame == other.end_frame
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
            let end_tzid = self
                .end_frame
                .as_deref()
                .filter(|frame| !matches!(*frame, "DATE" | "floating" | "UTC"))
                .or(tzid);
            properties.push(bound_property("DTEND", end, end_tzid, true)?);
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
