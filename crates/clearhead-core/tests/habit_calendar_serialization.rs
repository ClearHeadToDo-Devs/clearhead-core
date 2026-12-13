//! Measure icalendar's two writers as they ship. Neither is used as is: Core
//! escapes TEXT and quotes parameters before the parser writer writes
//! (workspace/calendar/ics_write.rs, whose tests show meaning is kept).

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
