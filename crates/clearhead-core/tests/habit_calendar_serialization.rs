//! Measure the remaining library serialization blockers, not desired sync behavior.
//! The library migration must not use either path until these losses are fixed.

use icalendar::{Calendar, Component};

const RESOURCE: &str = concat!(
    "BEGIN:VCALENDAR\r\n",
    "VERSION:2.0\r\n",
    "PRODID:-//ClearHead//Habit serialization measurement//EN\r\n",
    "BEGIN:VTIMEZONE\r\n",
    "TZID:ClearHead-UTC+0530\r\n",
    "BEGIN:STANDARD\r\n",
    "DTSTART:19700101T000000\r\n",
    "TZOFFSETFROM:+0530\r\n",
    "TZOFFSETTO:+0530\r\n",
    "END:STANDARD\r\n",
    "END:VTIMEZONE\r\n",
    "BEGIN:VEVENT\r\n",
    "UID:01951111-0000-7000-8000-000000000061\r\n",
    "DTSTAMP:20261101T000000Z\r\n",
    "DTSTART;TZID=ClearHead-UTC+0530:20261105T090000\r\n",
    "SUMMARY:Review\r\n",
    "RRULE:FREQ=DAILY;COUNT=4\r\n",
    "EXDATE;TZID=ClearHead-UTC+0530:20261107T090000\r\n",
    "EXDATE;TZID=ClearHead-UTC+0530:20261108T090000\r\n",
    "X-PEER;X-SOURCE=phone:keep-this\r\n",
    "BEGIN:VALARM\r\n",
    "TRIGGER:-PT10M\r\n",
    "ACTION:DISPLAY\r\n",
    "DESCRIPTION:Reminder\r\n",
    "END:VALARM\r\n",
    "END:VEVENT\r\n",
    "BEGIN:VEVENT\r\n",
    "UID:01951111-0000-7000-8000-000000000061\r\n",
    "DTSTAMP:20261101T000000Z\r\n",
    "RECURRENCE-ID;TZID=ClearHead-UTC+0530:20261106T090000\r\n",
    "DTSTART;TZID=ClearHead-UTC+0530:20261106T110000\r\n",
    "SUMMARY:Moved slot\r\n",
    "END:VEVENT\r\n",
    "END:VCALENDAR\r\n",
);

#[test]
fn typed_formatter_injects_timestamps_into_alarm_timezone_and_standard() {
    let mut calendar: Calendar = RESOURCE.parse().unwrap();
    calendar
        .events_mut()
        .find(|event| event.property_value("RECURRENCE-ID").is_none())
        .unwrap()
        .summary("Weekly review")
        .add_property("RRULE", "FREQ=WEEKLY;COUNT=4");
    let written = calendar.to_string();
    let reparsed: Calendar = written.parse().unwrap();
    let zone = reparsed
        .components
        .iter()
        .find_map(|component| match component {
            icalendar::CalendarComponent::Other(other) if other.component_kind() == "VTIMEZONE" => {
                Some(other)
            }
            _ => None,
        })
        .unwrap();
    let master = reparsed
        .events()
        .find(|event| event.property_value("RECURRENCE-ID").is_none())
        .unwrap();
    assert_eq!(master.get_summary(), Some("Weekly review"));
    assert_eq!(master.property_value("RRULE"), Some("FREQ=WEEKLY;COUNT=4"));
    let alarm = &master.components()[0];
    let standard = &zone.components()[0];
    assert_eq!(alarm.component_kind(), "VALARM");
    assert_eq!(standard.component_kind(), "STANDARD");
    assert_eq!(alarm.property_value("TRIGGER"), Some("-PT10M"));
    assert_eq!(zone.property_value("TZID"), Some("ClearHead-UTC+0530"));
    assert_eq!(standard.property_value("TZOFFSETTO"), Some("+0530"));
    assert_eq!(RESOURCE.matches("DTSTAMP:").count(), 2);
    assert_eq!(written.matches("DTSTAMP:").count(), 5, "{written}");
    for component in [alarm, zone, standard] {
        assert!(component.property_value("DTSTAMP").is_some());
        // Removal from the public model does not suppress formatter insertion.
        let mut removed = component.clone();
        removed.remove_property("DTSTAMP");
        assert!(removed.property_value("DTSTAMP").is_none());
        assert!(removed.to_string().contains("DTSTAMP:"));
    }
}

#[test]
fn parser_formatter_avoids_augmentation_but_does_not_reescape_text() {
    for value in [
        "comma,semicolon;end",
        r"C:\next\node",
        "First line\nSecond line",
    ] {
        let property: String = icalendar::Property::new("DESCRIPTION", value)
            .try_into()
            .unwrap();
        let source = RESOURCE.replacen("SUMMARY:Review\r\n", &property, 1);
        let calendar: Calendar = source.parse().unwrap();
        let master = calendar
            .events()
            .find(|event| event.property_value("RECURRENCE-ID").is_none())
            .unwrap();
        assert_eq!(master.get_description(), Some(value));

        let parsed = icalendar::parser::Calendar::from(calendar);
        let written = parsed.to_string();
        assert_eq!(written.matches("DTSTAMP:").count(), 2, "{written}");
        assert_eq!(written.matches("UID:").count(), 2, "{written}");
        // The lower-level formatter writes decoded values verbatim: reserved
        // delimiters lose their escapes and a TEXT newline becomes a real line.
        assert!(written.contains(&format!("DESCRIPTION:{value}\r\n")));
        assert!(!written.contains(&property), "{written}");
        if value.contains('\\') {
            // Literal backslash-n changes to a newline on read. The library is
            // lenient about raw delimiters and LF, but they are not RFC TEXT.
            let reparsed: Calendar = written.parse().unwrap();
            let master = reparsed
                .events()
                .find(|event| event.property_value("RECURRENCE-ID").is_none())
                .unwrap();
            assert_eq!(master.get_description(), Some("C:\next\node"));
            assert_ne!(master.get_description(), Some(value), "{written}");
        }
    }
}

// --- Measurement: Core escapes TEXT, `parser::Calendar` writes -------------------
//
// The parser decodes TEXT while reading (`determin_value_type`), so the parsed
// tree holds decoded values and its writer emits them verbatim. This section
// measures whether a Core-owned pass that re-escapes exactly the properties the
// parser decoded lets that writer keep the resource's meaning.

mod escape_writer {
    use super::RESOURCE;
    use icalendar::parser::{self, Component, Property};
    use icalendar::{Calendar, Component as _, ValueType};
    use std::str::FromStr;

    /// RFC 5545 3.3.11, the inverse of the parser's `unescape_text` (which also
    /// accepts `\:` and `\N`, leniencies that decode to the same value).
    fn escape_text(value: &str) -> String {
        let mut out = String::with_capacity(value.len());
        for c in value.chars() {
            match c {
                '\\' => out.push_str(r"\\"),
                ',' => out.push_str(r"\,"),
                ';' => out.push_str(r"\;"),
                '\n' => out.push_str(r"\n"),
                c => out.push(c),
            }
        }
        out
    }

    /// Names the library decodes as TEXT, copied from icalendar 0.17.13
    /// `ValueType::by_name` (crate-private); every other name is not decoded.
    const TEXT_NAMES: &[&str] = &[
        "CALSCALE",
        "METHOD",
        "PRODID",
        "VERSION",
        "CATEGORIES",
        "CLASS",
        "COMMENT",
        "DESCRIPTION",
        "LOCATION",
        "RESOURCES",
        "STATUS",
        "SUMMARY",
        "TRANSP",
        "TZID",
        "TZNAME",
        "CONTACT",
        "RELATED-TO",
        "UID",
        "ACTION",
        "REQUEST-STATUS",
    ];

    /// Mirrors `determin_value_type`: a parseable `VALUE=` parameter wins, else
    /// the name decides (lowercase names are never typed; `X-` names are TEXT).
    fn is_text(property: &Property) -> bool {
        let declared = property
            .params
            .iter()
            .find(|param| param.key.as_str() == "VALUE")
            .and_then(|param| param.val.as_ref())
            .and_then(|value| ValueType::from_str(value.as_str()).ok());
        match declared {
            Some(kind) => kind == ValueType::Text,
            None => {
                let name = property.name.as_str();
                !name.chars().any(char::is_lowercase)
                    && (TEXT_NAMES.contains(&name) || name.starts_with("X-"))
            }
        }
    }

    /// Measured: the parser strips a parameter's DQUOTEs on read and its writer
    /// does not restore them, so `CN="Ann: B;C"` is written bare and reparses as
    /// `CN=Ann` plus a changed value. RFC 5545 3.2 requires quotes around `:;,`.
    fn quote_parameter(value: &str) -> String {
        if value.contains([':', ';', ',']) {
            format!("\"{value}\"")
        } else {
            value.to_owned()
        }
    }

    fn escape_properties(properties: &mut [Property<'static>]) {
        for property in properties.iter_mut() {
            for param in property.params.iter_mut() {
                param.val = param.val.take().map(|v| quote_parameter(v.as_str()).into());
            }
            if is_text(property) {
                property.val = escape_text(property.val.as_str()).into();
            }
        }
    }

    fn escape_component(component: &mut Component<'static>) {
        escape_properties(&mut component.properties);
        component.components.iter_mut().for_each(escape_component);
    }

    /// The candidate production function: typed calendar -> escaped parser tree.
    fn write(calendar: Calendar) -> String {
        let mut parsed = parser::Calendar::from(calendar);
        escape_properties(&mut parsed.properties);
        parsed.components.iter_mut().for_each(escape_component);
        parsed.to_string()
    }

    fn component_lines(path: &str, component: &Component, out: &mut Vec<String>) {
        let path = format!("{path}/{}", component.name.as_str());
        // The typed model keeps properties in a map and reorders them on the way
        // out (measured), so order within a component is not part of the meaning.
        let start = out.len();
        for property in &component.properties {
            let params: Vec<_> = property
                .params
                .iter()
                .map(|param| {
                    format!(
                        "{}={:?}",
                        param.key.as_str(),
                        param.val.as_ref().map(|v| v.as_str())
                    )
                })
                .collect();
            out.push(format!(
                "{path} {} {params:?} {:?}",
                property.name.as_str(),
                property.val.as_str()
            ));
        }
        out[start..].sort();
        for child in &component.components {
            component_lines(&path, child, out);
        }
    }

    /// Every component, property, parameter and decoded value, in order.
    fn meaning(text: &str) -> Vec<String> {
        let unfolded = parser::unfold(text);
        let calendar = parser::read_calendar(&unfolded).unwrap();
        let mut lines: Vec<_> = calendar
            .properties
            .iter()
            .map(|p| format!("{} {:?}", p.name.as_str(), p.val.as_str()))
            .collect();
        for component in &calendar.components {
            component_lines("", component, &mut lines);
        }
        lines
    }

    fn round_trip(source: &str) -> String {
        let written = write(source.parse().unwrap());
        assert_eq!(meaning(source), meaning(&written), "{written}");
        // Same parsed calendar twice, and write -> read -> write, are stable.
        assert_eq!(written, write(source.parse().unwrap()));
        assert_eq!(written, write(written.parse().unwrap()), "{written}");
        written
    }

    #[test]
    fn untouched_resource_keeps_meaning_without_augmentation() {
        let written = round_trip(RESOURCE);
        assert_eq!(written.matches("DTSTAMP:").count(), 2, "{written}");
        assert_eq!(written.matches("UID:").count(), 2, "{written}");
        assert_eq!(
            written.matches("EXDATE;TZID=ClearHead-UTC+0530:").count(),
            2
        );
        assert!(written.contains("X-PEER;X-SOURCE=phone:keep-this\r\n"));
        assert!(written.contains("RECURRENCE-ID;TZID=ClearHead-UTC+0530:20261106T090000\r\n"));
        let reparsed: Calendar = written.parse().unwrap();
        let zone = reparsed.components.iter().find_map(|c| match c {
            icalendar::CalendarComponent::Other(o) if o.component_kind() == "VTIMEZONE" => Some(o),
            _ => None,
        });
        let zone = zone.unwrap();
        assert!(zone.property_value("DTSTAMP").is_none() && zone.property_value("UID").is_none());
        let standard = &zone.components()[0];
        assert!(
            standard.property_value("DTSTAMP").is_none()
                && standard.property_value("UID").is_none()
        );
    }

    #[test]
    fn text_values_reparse_to_themselves() {
        let long = format!("{} ünï {}", "word ".repeat(30), "tail,".repeat(20));
        for value in [
            "comma,semicolon;end",
            r"C:\next\node",
            "First line\nSecond line",
            r"literal \n and \\ and \,",
            "trailing backslash\\",
            "colon: kept",
            long.as_str(),
        ] {
            let property: String = icalendar::Property::new("DESCRIPTION", value)
                .try_into()
                .unwrap();
            let note: String = icalendar::Property::new("X-NOTE", value)
                .try_into()
                .unwrap();
            let source = RESOURCE.replacen("SUMMARY:Review\r\n", &format!("{property}{note}"), 1);
            let written = round_trip(&source);
            let reparsed: Calendar = written.parse().unwrap();
            let master = reparsed
                .events()
                .find(|event| event.property_value("RECURRENCE-ID").is_none())
                .unwrap();
            assert_eq!(master.get_description(), Some(value), "{written}");
            assert_eq!(master.property_value("X-NOTE"), Some(value), "{written}");
        }
    }

    #[test]
    fn value_parameter_decides_which_properties_are_text() {
        // VALUE=TEXT on a non-TEXT name is decoded by the parser, so it is escaped;
        // VALUE=URI on a TEXT name is not decoded, so it must stay verbatim.
        let source = RESOURCE.replacen(
            "SUMMARY:Review\r\n",
            "URL;VALUE=TEXT:a\\,b\\;c\r\nLOCATION;VALUE=URI:raw\\path,here\r\nx-lower:a\\,b\r\n",
            1,
        );
        let written = round_trip(&source);
        assert!(
            written.contains("URL;VALUE=TEXT:a\\,b\\;c\r\n"),
            "{written}"
        );
        assert!(
            written.contains("LOCATION;VALUE=URI:raw\\path,here\r\n"),
            "{written}"
        );
        assert!(written.contains("x-lower:a\\,b\r\n"), "{written}");
    }

    #[test]
    fn quoted_parameters_and_property_order() {
        let source = RESOURCE.replacen(
            "SUMMARY:Review\r\n",
            "ATTENDEE;CN=\"Ann: B;C\";X-N=plain:mailto:ann@example.com\r\nSUMMARY:Review\r\n",
            1,
        );
        let written = round_trip(&source);
        assert!(
            written.contains("ATTENDEE;CN=\"Ann: B;C\";X-N=plain:mailto:ann@example.com\r\n"),
            "{written}"
        );
        // Measured: property order inside a component is not preserved (the typed
        // model sorts them), which `meaning` deliberately ignores.
        assert_ne!(written.find("UID:"), source.find("UID:"));
    }

    #[test]
    fn edited_series_keeps_everything_else() {
        let mut calendar: Calendar = RESOURCE.parse().unwrap();
        calendar
            .events_mut()
            .find(|event| event.property_value("RECURRENCE-ID").is_none())
            .unwrap()
            .summary("Weekly, review; C:\\x")
            .add_property("RRULE", "FREQ=WEEKLY;COUNT=4");
        let written = write(calendar);
        let reparsed: Calendar = written.parse().unwrap();
        let master = reparsed
            .events()
            .find(|event| event.property_value("RECURRENCE-ID").is_none())
            .unwrap();
        assert_eq!(master.get_summary(), Some("Weekly, review; C:\\x"));
        assert_eq!(written.matches("DTSTAMP:").count(), 2, "{written}");
        assert_eq!(written.matches("EXDATE").count(), 2, "{written}");
    }
}
