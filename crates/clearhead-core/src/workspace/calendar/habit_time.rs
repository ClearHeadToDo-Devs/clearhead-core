//! Wall-time decoding shared by Habit series and occurrence reconciliation.

use chrono::{Datelike, FixedOffset, NaiveDate, NaiveDateTime, NaiveTime, Timelike};
use chrono_tz::Tz;
use icalendar::{Calendar, CalendarComponent, Component, Property};

use super::ics::tzid_names_utc;
use crate::domain::habit_slots::series_offset;
use crate::domain::time::{Bound, Precision};

const FIXED_PREFIX: &str = "ClearHead-UTC";
const FIXED_ORIGIN: &str = "00010101T000000";

/// Read a calendar timestamp without interpreting it in the host's zone. An
/// all-day DTEND is exclusive on the wire but inclusive in the text block.
pub(super) fn read_bound(calendar: &Calendar, property: &Property) -> Result<Bound, String> {
    let key = property.key();
    let value = property.value();
    let value_type = property.params().get("VALUE").map(|p| p.value());
    let tzid = property.params().get("TZID").map(|p| p.value());
    let invalid = || format!("invalid {key} value '{value}'");
    if value_type == Some("DATE") {
        if tzid.is_some() || value.len() != 8 {
            return Err(invalid());
        }
        let date = NaiveDate::parse_from_str(value, "%Y%m%d").map_err(|_| invalid())?;
        let date = if key == "DTEND" {
            date.pred_opt().ok_or_else(invalid)?
        } else {
            date
        };
        return Ok(Bound {
            local: date.and_time(NaiveTime::MIN),
            offset: None,
            zone: None,
            precision: Precision::Day,
        });
    }
    if value_type.is_some_and(|kind| kind != "DATE-TIME") {
        return Err(invalid());
    }
    let utc = value.ends_with('Z');
    let wall = value.strip_suffix('Z').unwrap_or(value);
    if wall.len() != 15 || (utc && tzid.is_some_and(|tzid| !tzid_names_utc(tzid))) {
        return Err(invalid());
    }
    let local = NaiveDateTime::parse_from_str(wall, "%Y%m%dT%H%M%S").map_err(|_| invalid())?;
    let offset = match tzid {
        Some(_) if utc => FixedOffset::east_opt(0),
        Some(tzid) => Some(read_tzid(calendar, tzid, local)?),
        None if utc => FixedOffset::east_opt(0),
        None => None,
    };
    // A time on the minute is written to the minute, as the one-off reader
    // writes it (`ics.rs`): `12:00`, not `12:00:00`.
    let precision = if local.second() == 0 {
        Precision::Minute
    } else {
        Precision::Second
    };
    Ok(Bound {
        local,
        offset,
        zone: None,
        precision,
    })
}

fn read_tzid(calendar: &Calendar, tzid: &str, wall: NaiveDateTime) -> Result<FixedOffset, String> {
    if let Ok(zone) = tzid.parse::<Tz>() {
        return series_offset(zone, wall).map_err(|error| format!("TZID '{tzid}': {error}"));
    }
    read_fixed_timezone(calendar, tzid).ok_or_else(|| {
        format!(
            "unsupported TZID '{tzid}'; use an IANA zone or a ClearHead fixed-offset definition"
        )
    })
}

fn read_fixed_timezone(calendar: &Calendar, tzid: &str) -> Option<FixedOffset> {
    let label = tzid.strip_prefix(FIXED_PREFIX)?;
    let offset: FixedOffset = label.parse().ok()?;
    if label != offset_label(offset) || offset.local_minus_utc() == 0 {
        return None;
    }
    let mut zones = calendar
        .components
        .iter()
        .filter_map(|component| match component {
            CalendarComponent::Other(zone)
                if zone.component_kind() == "VTIMEZONE"
                    && zone.property_value("TZID") == Some(tzid) =>
            {
                Some(zone)
            }
            _ => None,
        });
    let zone = zones.next()?;
    let [standard] = zone.components() else {
        return None;
    };
    // Do not trust the name alone: a peer may have changed the observance.
    (zones.next().is_none()
        && standard.component_kind() == "STANDARD"
        && standard.components().is_empty()
        && standard.properties().len() == 3
        && standard
            .properties()
            .values()
            .all(|p| p.params().is_empty())
        && standard.multi_properties().is_empty()
        && standard.property_value("DTSTART") == Some(FIXED_ORIGIN)
        && standard.property_value("TZOFFSETFROM") == Some(label)
        && standard.property_value("TZOFFSETTO") == Some(label))
    .then_some(offset)
}

/// An RFC 5545 VTIMEZONE for an IANA zone, built from the time zone data Core
/// resolves zones with (chrono-tz, through calcard), from the start of
/// `from`'s year for a century.
pub(super) fn iana_timezone(tzid: &str, from: NaiveDateTime) -> Result<String, String> {
    let mut calendar =
        calcard::icalendar::ICalendar::parse("BEGIN:VCALENDAR\r\nVERSION:2.0\r\nEND:VCALENDAR\r\n")
            .map_err(|_| "cannot start a calendar for a time zone".to_string())?;
    let year = NaiveDate::from_ymd_opt(from.year(), 1, 1)
        .ok_or("time outside supported range")?
        .and_time(NaiveTime::MIN)
        .and_utc()
        .timestamp();
    const CENTURY: i64 = 100 * 366 * 86_400;
    calendar
        .add_timezone(tzid, year, year + CENTURY)
        .ok_or_else(|| format!("no time zone data for {tzid}"))?;
    let text = calendar
        .to_string()
        .replace("\r\n", "\n")
        .replace('\n', "\r\n");
    const END: &str = "END:VTIMEZONE\r\n";
    let (start, end) = text
        .find("BEGIN:VTIMEZONE")
        .zip(text.find(END))
        .ok_or_else(|| format!("no VTIMEZONE written for {tzid}"))?;
    Ok(text[start..end + END.len()].to_owned())
}

/// Add the VTIMEZONE for `tzid` when it is an IANA zone the calendar does not
/// define yet.
pub(super) fn define_iana_zone(
    calendar: &mut Calendar,
    tzid: &str,
    from: NaiveDateTime,
) -> Result<(), String> {
    let defined = calendar.components.iter().any(|component| {
        matches!(component, CalendarComponent::Other(zone)
            if zone.component_kind() == "VTIMEZONE" && zone.property_value("TZID") == Some(tzid))
    });
    if defined || !iana_frame(tzid) {
        return Ok(());
    }
    calendar
        .components
        .push(iana_timezone(tzid, from)?.parse()?);
    Ok(())
}

/// Relabel every time the calendar holds in `from` as the same wall time in
/// `to`, define `to`, and drop zones no time names any more: when the host's
/// zone changes, a time sync wrote keeps its wall time (platform Decision 77).
pub(super) fn rezone(calendar: &mut Calendar, from: &str, to: &str) -> Result<(), String> {
    let in_from = |p: &Property| p.params().get("TZID").is_some_and(|t| t.value() == from);
    let mut first: Option<NaiveDateTime> = None;
    let mut relabel = |p: &Property| {
        if let Ok(wall) = NaiveDateTime::parse_from_str(p.value(), "%Y%m%dT%H%M%S") {
            first = Some(first.map_or(wall, |first| first.min(wall)));
        }
        let mut p = p.clone();
        p.add_parameter("TZID", to);
        p
    };
    for component in &mut calendar.components {
        let CalendarComponent::Event(event) = component else {
            continue;
        };
        let single: Vec<Property> = event
            .properties()
            .values()
            .filter(|p| in_from(p))
            .map(&mut relabel)
            .collect();
        for property in single {
            event.append_property(property);
        }
        let multi: Vec<(String, Vec<Property>)> = event
            .multi_properties()
            .iter()
            .filter(|(_, properties)| properties.iter().any(in_from))
            .map(|(key, properties)| {
                let properties = properties
                    .iter()
                    .map(|p| if in_from(p) { relabel(p) } else { p.clone() })
                    .collect();
                (key.clone(), properties)
            })
            .collect();
        for (key, properties) in multi {
            event.remove_multi_property(&key);
            for property in properties {
                event.append_multi_property(property);
            }
        }
    }
    if let Some(first) = first {
        define_iana_zone(calendar, to, first)?;
    }
    prune_zones(calendar);
    Ok(())
}

/// Drop the VTIMEZONEs no time in the calendar names.
pub(super) fn prune_zones(calendar: &mut Calendar) {
    let named: std::collections::BTreeSet<String> = calendar
        .components
        .iter()
        .filter_map(|component| match component {
            CalendarComponent::Event(event) => Some((event.properties(), event.multi_properties())),
            CalendarComponent::Todo(todo) => Some((todo.properties(), todo.multi_properties())),
            _ => None,
        })
        .flat_map(|(single, multi)| single.values().chain(multi.values().flatten()))
        .filter_map(|p| p.params().get("TZID").map(|t| t.value().to_owned()))
        .collect();
    calendar.components.retain(|component| {
        !matches!(component, CalendarComponent::Other(zone)
            if zone.component_kind() == "VTIMEZONE"
                && zone.property_value("TZID").is_some_and(|tzid| !named.contains(tzid)))
    });
}

/// Whether a series frame names an IANA zone, which needs a VTIMEZONE. The
/// frames `DATE`, `floating` and `UTC` (written `Z`) need none.
pub(super) fn iana_frame(frame: &str) -> bool {
    !matches!(frame, "DATE" | "floating" | "UTC") && frame.parse::<chrono_tz::Tz>().is_ok()
}

pub(super) fn fixed_tzid(offset: FixedOffset) -> String {
    format!("{FIXED_PREFIX}{}", offset_label(offset))
}

/// The iCalendar library adds UID and DTSTAMP to `Other` components. Write
/// this constant definition directly: neither property belongs in a zone.
pub(super) fn fixed_timezone(offset: FixedOffset) -> String {
    let tzid = fixed_tzid(offset);
    let label = offset_label(offset);
    format!(
        "BEGIN:VTIMEZONE\r\nTZID:{tzid}\r\nBEGIN:STANDARD\r\nDTSTART:{FIXED_ORIGIN}\r\nTZOFFSETFROM:{label}\r\nTZOFFSETTO:{label}\r\nEND:STANDARD\r\nEND:VTIMEZONE\r\n"
    )
}

fn offset_label(offset: FixedOffset) -> String {
    let seconds = offset.local_minus_utc();
    let sign = if seconds < 0 { '-' } else { '+' };
    let seconds = seconds.unsigned_abs();
    format!("{sign}{:02}{:02}", seconds / 3600, seconds / 60 % 60)
}

#[cfg(test)]
mod tests {
    use super::*;
    use chrono::Utc;

    #[test]
    fn iana_folds_and_gaps_follow_the_native_slot_rules() {
        let calendar = Calendar::new();
        for (wall, utc) in [
            ("20261101T013000", "2026-11-01T08:30:00Z"),
            ("20260308T023000", "2026-03-08T10:30:00Z"),
        ] {
            let mut property = Property::new("DTSTART", wall);
            property.add_parameter("TZID", "America/Los_Angeles");
            assert_eq!(
                read_bound(&calendar, &property).unwrap().at_in(&Utc),
                utc.parse::<chrono::DateTime<Utc>>().unwrap()
            );
        }
    }

    #[test]
    fn a_utc_time_reads_as_utc_only_when_its_tzid_names_utc() {
        let calendar = Calendar::new();
        let mut agreeing = Property::new("DTSTART", "20261223T080000Z");
        agreeing.add_parameter("TZID", "UTC");
        let slot = read_bound(&calendar, &agreeing).unwrap();
        assert_eq!(slot.offset, FixedOffset::east_opt(0));
        assert_eq!(slot.at_in(&Utc).to_rfc3339(), "2026-12-23T08:00:00+00:00");

        let mut contradicting = Property::new("DTSTART", "20261223T080000Z");
        contradicting.add_parameter("TZID", "America/New_York");
        assert!(read_bound(&calendar, &contradicting).is_err());
    }

    #[test]
    fn fixed_zone_is_verified_before_use() {
        let offset = FixedOffset::east_opt(5 * 3600 + 30 * 60).unwrap();
        let zone = fixed_timezone(offset);
        let mut property = Property::new("RECURRENCE-ID", "20261109T001500");
        property.add_parameter("TZID", &fixed_tzid(offset));
        let calendar: Calendar =
            format!("BEGIN:VCALENDAR\r\nVERSION:2.0\r\n{zone}END:VCALENDAR\r\n")
                .parse()
                .unwrap();
        let slot = read_bound(&calendar, &property).unwrap();
        assert_eq!(slot.offset, Some(offset));
        assert_eq!(slot.at_in(&Utc).to_rfc3339(), "2026-11-08T18:45:00+00:00");
        let altered: Calendar = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\n{}END:VCALENDAR\r\n",
            zone.replace("TZOFFSETTO:+0530", "TZOFFSETTO:+0630")
        )
        .parse()
        .unwrap();
        for calendar in [Calendar::new(), altered] {
            assert!(
                read_bound(&calendar, &property)
                    .unwrap_err()
                    .contains("unsupported TZID")
            );
        }
    }
}
