//! Recurrence enumeration in a Habit's series frame: DATE, floating, fixed
//! offset or an IANA zone (ics_schedule_spec.md, Canonical slot keys).

use std::collections::HashSet;

use chrono::{DateTime, FixedOffset, NaiveDate, NaiveDateTime, NaiveTime, SecondsFormat, TimeZone};
use rrule::{RRule, RRuleSet, Tz, Unvalidated};

use super::habit_slots::{NativeSlot, SlotFrame, SlotKey, canonical_slot, series_offset};
use super::time::{Bound, Precision};

/// Expand in series wall time. UTC is a neutral coordinate for the recurrence
/// library, not a conversion of DATE or floating values to an instant.
pub(crate) fn text_recurrence(anchor: Bound, rule: &str) -> Result<RRuleSet, String> {
    recurrence(anchor, &anchor_frame(anchor), rule)
}

fn recurrence(anchor: Bound, frame: &SlotFrame, rule: &str) -> Result<RRuleSet, String> {
    if rule.trim().is_empty() {
        return Err("Habit requires a recurrence rule".into());
    }
    let rule = rule.trim().to_ascii_uppercase();
    let parts: Vec<_> = rule.split(';').collect();
    if parts.iter().any(|part| part.starts_with("COUNT="))
        && parts.iter().any(|part| part.starts_with("UNTIL="))
    {
        return Err("Habit recurrence cannot combine COUNT and UNTIL".into());
    }
    let rule = parts
        .iter()
        .map(|part| match part.strip_prefix("UNTIL=") {
            Some(until) => wall_until(anchor, frame, until),
            None => Ok((*part).to_owned()),
        })
        .collect::<Result<Vec<_>, _>>()?
        .join(";");
    let start = Tz::UTC.from_utc_datetime(&wall(anchor, frame));
    rule.parse::<RRule<Unvalidated>>()
        .and_then(|rule| rule.build(start))
        .map_err(|error| format!("invalid Habit recurrence: {error}"))
}

/// The frame a text-only Habit line implies: its anchor's written form.
fn anchor_frame(anchor: Bound) -> SlotFrame {
    match (anchor.precision, anchor.offset) {
        (Precision::Day, _) => SlotFrame::Date,
        (_, None) if anchor.zone.is_some() => SlotFrame::Tzid(anchor.zone.unwrap()),
        (_, None) => SlotFrame::Floating,
        (_, Some(_)) => SlotFrame::UtcOffset,
    }
}

/// The anchor's wall time in the series frame.
fn wall(anchor: Bound, frame: &SlotFrame) -> NaiveDateTime {
    match (frame, anchor.offset) {
        (SlotFrame::Tzid(zone), Some(offset)) => anchor
            .local
            .checked_sub_offset(offset)
            .map_or(anchor.local, |utc| {
                zone.from_utc_datetime(&utc).naive_local()
            }),
        _ => anchor.local,
    }
}

fn wall_until(anchor: Bound, frame: &SlotFrame, until: &str) -> Result<String, String> {
    let error = || {
        format!("invalid Habit recurrence: UNTIL {until} does not match the anchor's time frame")
    };
    let utc = || NaiveDateTime::parse_from_str(until, "%Y%m%dT%H%M%SZ").ok();
    let wall = match (frame, anchor.offset) {
        (SlotFrame::Date, _) => NaiveDate::parse_from_str(until, "%Y%m%d")
            .map_err(|_| error())?
            .and_time(NaiveTime::MIN),
        (SlotFrame::Tzid(zone), _) => utc()
            .map(|utc| zone.from_utc_datetime(&utc).naive_local())
            .ok_or_else(error)?,
        (_, Some(offset)) => utc()
            .and_then(|utc| utc.checked_add_offset(offset))
            .ok_or_else(error)?,
        (_, None) => NaiveDateTime::parse_from_str(until, "%Y%m%dT%H%M%S").map_err(|_| error())?,
    };
    // The library parses a non-Z UNTIL in the process timezone. Mark this
    // synthetic wall coordinate Z to keep it in the same frame as DTSTART.
    Ok(format!("UNTIL={}", wall.format("%Y%m%dT%H%M%SZ")))
}

/// A Habit's recurrence set: its `R:` rule from the `@` anchor, plus RDATE,
/// minus EXDATE, all read in the series frame the calendar recorded.
pub struct HabitSchedule {
    anchor: Bound,
    frame: SlotFrame,
    rule: String,
    rdate: Vec<NaiveDateTime>,
    excluded: HashSet<SlotKey>,
}

impl HabitSchedule {
    /// `frame` is the sidecar's recorded series frame, if any; `exdate` and
    /// `rdate` are its EXDATE and RDATE property lines.
    pub fn new(
        anchor: Bound,
        rule: &str,
        frame: Option<&str>,
        exdate: &[String],
        rdate: &[String],
    ) -> Result<Self, String> {
        let frame = series_frame(anchor, frame)?;
        recurrence(anchor, &frame, rule)?;
        let read = |lines: &[String], key| -> Result<Vec<NativeSlot>, String> {
            let mut slots = Vec::new();
            for line in lines {
                slots.extend(exception_slots(line, key, &frame)?);
            }
            Ok(slots)
        };
        let offset = anchor
            .offset
            .unwrap_or_else(|| FixedOffset::east_opt(0).unwrap());
        Ok(Self {
            rdate: read(rdate, "RDATE")?
                .iter()
                .map(|slot| {
                    slot.position_in(offset)
                        .ok_or("RDATE outside supported range")
                })
                .collect::<Result<_, _>>()?,
            excluded: read(exdate, "EXDATE")?
                .into_iter()
                .map(|slot| slot.key)
                .collect(),
            anchor,
            frame,
            rule: rule.to_owned(),
        })
    }

    pub fn frame(&self) -> &SlotFrame {
        &self.frame
    }

    pub fn excluded(&self) -> &HashSet<SlotKey> {
        &self.excluded
    }

    /// Whether `key` names a slot of the set that no EXDATE removes. Keys of
    /// one frame sort in time order, so the search stops at the first slot
    /// at or after `key`; a key in another frame names no slot.
    pub fn contains(&self, key: &SlotKey) -> Result<bool, String> {
        if self.excluded.contains(key) {
            return Ok(false);
        }
        let any = DateTime::UNIX_EPOCH.fixed_offset();
        for (_, slot) in self.slots(&any)? {
            let slot = slot?;
            if slot.key.as_str().split_once(':').map(|(frame, _)| frame)
                != key.as_str().split_once(':').map(|(frame, _)| frame)
            {
                return Ok(false);
            }
            if slot.key.as_str() >= key.as_str() {
                return Ok(slot.key == *key);
            }
        }
        Ok(false)
    }

    /// Every slot of the set in order, flagged whether it has arrived by `now`.
    /// Excluded slots are included; the caller skips them by key.
    pub fn slots(
        &self,
        now: &DateTime<FixedOffset>,
    ) -> Result<impl Iterator<Item = (bool, Result<NativeSlot, String>)> + use<>, String> {
        let mut set = recurrence(self.anchor, &self.frame, &self.rule)?;
        for at in &self.rdate {
            set = set.rdate(Tz::UTC.from_utc_datetime(at));
        }
        let anchor = self.anchor;
        let frame = self.frame.clone();
        let now = *now;
        Ok(set.into_iter().map(move |at| {
            let wall = at.naive_utc();
            let slot = canonical_slot(frame.clone(), &label(anchor, &frame, wall));
            let arrived = match &frame {
                SlotFrame::Date => wall <= now.date_naive().and_time(NaiveTime::MIN),
                SlotFrame::Floating => wall <= now.naive_local(),
                SlotFrame::UtcOffset => {
                    let offset = anchor.offset.expect("offset frame has an offset");
                    wall <= now.with_timezone(&offset).naive_local()
                }
                SlotFrame::Tzid(zone) => series_offset(*zone, wall)
                    .ok()
                    .and_then(|offset| wall.checked_sub_offset(offset))
                    .is_some_and(|utc| utc <= now.naive_utc()),
            };
            (arrived, slot)
        }))
    }
}

fn label(anchor: Bound, frame: &SlotFrame, wall: NaiveDateTime) -> String {
    match frame {
        SlotFrame::Date => wall.date().to_string(),
        SlotFrame::UtcOffset => anchor
            .offset
            .expect("offset frame has an offset")
            .from_local_datetime(&wall)
            .single()
            .unwrap()
            .to_rfc3339_opts(SecondsFormat::Secs, true),
        SlotFrame::Floating | SlotFrame::Tzid(_) => wall.format("%Y-%m-%dT%H:%M:%S").to_string(),
    }
}

/// The series frame from the sidecar's recorded frame and the `@` anchor. A
/// ClearHead fixed-offset zone is the anchor's own offset; an IANA zone must
/// give the anchor the offset it was written with.
fn series_frame(anchor: Bound, recorded: Option<&str>) -> Result<SlotFrame, String> {
    let implied = anchor_frame(anchor);
    if let Some(zone) = anchor.zone {
        // A zone written in the text is the frame; a recorded one must agree.
        return match recorded {
            Some(name) if name != zone.name() => Err(format!(
                "Habit time frame '{name}' does not match its @ anchor"
            )),
            _ => Ok(implied),
        };
    }
    let Some(name) = recorded else {
        return Ok(implied);
    };
    let mismatch = || format!("Habit time frame '{name}' does not match its @ anchor");
    let named = match name.to_ascii_lowercase().as_str() {
        "date" => SlotFrame::Date,
        "floating" => SlotFrame::Floating,
        "utc" => SlotFrame::UtcOffset,
        _ if name.starts_with("ClearHead-UTC") => SlotFrame::UtcOffset,
        _ => {
            let zone: chrono_tz::Tz = name
                .parse()
                .map_err(|_| format!("unsupported Habit time zone '{name}'"))?;
            let offset = anchor.offset.ok_or_else(mismatch)?;
            if anchor.precision == Precision::Day || series_offset(zone, anchor.local)? != offset {
                return Err(mismatch());
            }
            return Ok(SlotFrame::Tzid(zone));
        }
    };
    if named != implied {
        return Err(mismatch());
    }
    Ok(named)
}

/// The slots an EXDATE or RDATE line names, read in the series frame.
fn exception_slots(line: &str, key: &str, frame: &SlotFrame) -> Result<Vec<NativeSlot>, String> {
    let invalid = |why: &str| format!("{key} '{line}' {why}");
    let (head, values) = line
        .split_once(':')
        .ok_or_else(|| invalid("has no value"))?;
    let mut parts = head.split(';');
    if !parts
        .next()
        .is_some_and(|name| name.eq_ignore_ascii_case(key))
    {
        return Err(invalid("is not a {key} line").replace("{key}", key));
    }
    let (mut value_type, mut tzid) = (None, None);
    for param in parts {
        match param.split_once('=') {
            Some((name, value)) if name.eq_ignore_ascii_case("VALUE") => value_type = Some(value),
            Some((name, value)) if name.eq_ignore_ascii_case("TZID") => tzid = Some(value),
            _ => {}
        }
    }
    let date = value_type.is_some_and(|kind| kind.eq_ignore_ascii_case("DATE"));
    if value_type.is_some_and(|kind| !date && !kind.eq_ignore_ascii_case("DATE-TIME")) {
        return Err(invalid("uses an unsupported value type"));
    }
    values
        .split(',')
        .map(|value| {
            let utc = value.ends_with('Z');
            let slot = match frame {
                SlotFrame::Date if date => canonical_slot(SlotFrame::Date, value),
                SlotFrame::Floating if !date && tzid.is_none() && !utc => {
                    canonical_slot(SlotFrame::Floating, value)
                }
                SlotFrame::UtcOffset if !date && tzid.is_none() && utc => {
                    canonical_slot(SlotFrame::UtcOffset, value)
                }
                SlotFrame::UtcOffset if !date && !utc => {
                    let offset: FixedOffset = tzid
                        .and_then(|name| name.strip_prefix("ClearHead-UTC"))
                        .and_then(|label| label.parse().ok())
                        .ok_or_else(|| invalid("does not match the series frame"))?;
                    let wall = NaiveDateTime::parse_from_str(value, "%Y%m%dT%H%M%S")
                        .map_err(|_| invalid("has an invalid time"))?;
                    let at = offset.from_local_datetime(&wall).single().unwrap();
                    canonical_slot(SlotFrame::UtcOffset, &at.to_rfc3339())
                }
                SlotFrame::Tzid(zone) if !date && utc => {
                    let utc = NaiveDateTime::parse_from_str(value, "%Y%m%dT%H%M%SZ")
                        .map_err(|_| invalid("has an invalid time"))?;
                    let wall = zone.from_utc_datetime(&utc).naive_local();
                    canonical_slot(frame.clone(), &wall.format("%Y-%m-%dT%H:%M:%S").to_string())
                }
                SlotFrame::Tzid(zone) if !date && tzid == Some(zone.name()) => {
                    canonical_slot(frame.clone(), value)
                }
                _ => return Err(invalid("does not match the series frame")),
            };
            slot.map_err(|error| invalid(&error))
        })
        .collect()
}
