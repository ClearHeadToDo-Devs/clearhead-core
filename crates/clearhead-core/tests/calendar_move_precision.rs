use chrono::{DateTime, Duration, Local, Timelike};
use clearhead_core::domain::time::{
    Planned, Precision, planned_end, planned_start, with_planned_end, with_planned_start,
};

fn instant(value: &str) -> DateTime<Local> {
    DateTime::parse_from_rfc3339(value)
        .unwrap()
        .with_timezone(&Local)
}

fn assert_round_trip(planned: Planned) {
    let reparsed: Planned = planned.to_string().parse().unwrap();
    assert_eq!(planned, reparsed);
    assert_eq!(
        planned_start(Some(&planned)),
        planned_start(Some(&reparsed))
    );
    assert_eq!(planned_end(Some(&planned)), planned_end(Some(&reparsed)));
    assert_eq!(planned.duration(), reparsed.duration());
}

#[test]
fn moving_a_minute_start_truncates_seconds_and_nanos_on_both_bounds() {
    for zone in ["Z", "+05:30", "-07:00", ""] {
        for bounded in [false, true] {
            let start = format!("2037-01-05T09:00{zone}");
            let written = if bounded {
                format!("{start}/2037-01-05T10:00{zone}")
            } else {
                start
            };
            let original: Planned = written.parse().unwrap();
            // The bounded UTC case requests exactly 11:00:30Z; also cover nanos.
            let at = original.start.at()
                + Duration::hours(2)
                + Duration::seconds(30)
                + Duration::nanoseconds(if bounded { 0 } else { 123_456_789 });
            let moved = with_planned_start(Some(original), Some(at)).unwrap();
            assert_eq!(moved.start.precision, Precision::Minute);
            assert_eq!(moved.start.offset, original.start.offset);
            assert_eq!(moved.start.local, original.start.local + Duration::hours(2));
            assert_eq!(
                planned_start(Some(&moved)),
                Some(at.with_second(0).unwrap().with_nanosecond(0).unwrap())
            );
            assert_eq!(
                moved.start.xsd(),
                (format!("2037-01-05T11:00:00{zone}"), "dateTime")
            );
            assert_eq!(moved.duration(), original.duration());
            if let Some(end) = moved.end {
                assert_eq!(end.precision, Precision::Minute);
                assert_eq!(end.offset, original.end.unwrap().offset);
                assert_eq!(end.local, original.end.unwrap().local + Duration::hours(2));
                assert_eq!(
                    end.xsd(),
                    (format!("2037-01-05T12:00:00{zone}"), "dateTime")
                );
            }
            assert_round_trip(moved);
        }
    }
}

#[test]
fn changing_a_minute_end_truncates_seconds_and_nanos() {
    for zone in ["Z", "+05:30", "-07:00", ""] {
        let original: Planned = format!("2037-01-05T09:00Z/2037-01-05T10:00{zone}")
            .parse()
            .unwrap();
        let end = original.end.unwrap();
        let at = end.at()
            + Duration::hours(2)
            + Duration::seconds(30)
            + Duration::nanoseconds(123_456_789);
        let moved = with_planned_end(Some(original), Some(at)).unwrap();
        assert_eq!(moved.start, original.start);
        let moved_end = moved.end.unwrap();
        assert_eq!(moved_end.precision, Precision::Minute);
        assert_eq!(moved_end.offset, end.offset);
        assert_eq!(moved_end.local, end.local + Duration::hours(2));
        assert_eq!(
            planned_end(Some(&moved)),
            Some(at.with_second(0).unwrap().with_nanosecond(0).unwrap())
        );
        assert_eq!(
            moved_end.xsd(),
            (format!("2037-01-05T12:00:00{zone}"), "dateTime")
        );
        assert_round_trip(moved);
    }
}

#[test]
fn moving_second_precision_bounds_keeps_the_exact_seconds() {
    for zone in ["Z", "+05:30", "-07:00", ""] {
        let original: Planned = format!("2037-01-05T09:00:15{zone}/2037-01-05T10:00:45{zone}")
            .parse()
            .unwrap();
        let at = original.start.at() + Duration::hours(2) + Duration::seconds(15);
        let moved = with_planned_start(Some(original), Some(at)).unwrap();
        assert_eq!(
            moved.to_string(),
            format!("2037-01-05T11:00:30{zone}/2037-01-05T12:01:00{zone}")
        );
        assert_eq!(moved.start.precision, Precision::Second);
        assert_eq!(planned_start(Some(&moved)), Some(at));
        assert_eq!(moved.duration(), original.duration());
        assert_round_trip(moved);

        let at = original.end.unwrap().at() + Duration::hours(2) + Duration::seconds(15);
        let resized = with_planned_end(Some(original), Some(at)).unwrap();
        assert_eq!(resized.start, original.start);
        assert_eq!(resized.end.unwrap().precision, Precision::Second);
        assert_eq!(planned_end(Some(&resized)), Some(at));
        assert_round_trip(resized);
    }
}

#[test]
fn a_mixed_precision_move_truncates_only_the_minute_bound() {
    for written in [
        "2037-01-05T09:00Z/2037-01-05T10:00:15Z",
        "2037-01-05T09:00:00Z/2037-01-05T10:00Z",
    ] {
        let original: Planned = written.parse().unwrap();
        let moved =
            with_planned_start(Some(original), Some(instant("2037-01-05T11:00:30Z"))).unwrap();
        for (before, after) in [
            (original.start, moved.start),
            (original.end.unwrap(), moved.end.unwrap()),
        ] {
            let seconds = if before.precision == Precision::Minute {
                0
            } else {
                30
            };
            assert_eq!(
                after.local,
                before.local + Duration::hours(2) + Duration::seconds(seconds)
            );
            assert_eq!(after.precision, before.precision);
        }
        assert_round_trip(moved);
    }
}

#[test]
fn floating_moves_across_dst_use_elapsed_time_in_an_explicit_non_utc_zone() {
    const CHILD: &str = "CLEARHEAD_CALENDAR_DST_CHILD";
    const ZONE: &str = "EST5EDT,M3.2.0,M11.1.0";
    if std::env::var_os(CHILD).is_none() {
        // Run this already-built test binary, not cargo: its forced TZ cannot
        // override the child's environment, and Local starts with a fresh cache.
        let output = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "floating_moves_across_dst_use_elapsed_time_in_an_explicit_non_utc_zone",
                "--nocapture",
            ])
            .env(CHILD, "1")
            .env("TZ", ZONE)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "child failed:\n{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        return;
    }
    assert_eq!(std::env::var("TZ").unwrap(), ZONE);
    let original: Planned = "2026-03-07T09:00/2026-03-07T10:00".parse().unwrap();
    let at = instant("2026-03-08T13:00:00Z");
    assert_eq!(original.start.at().offset().local_minus_utc(), -5 * 3600);
    assert_eq!(at.offset().local_minus_utc(), -4 * 3600);
    assert_eq!(at - original.start.at(), Duration::hours(23));
    let moved = with_planned_start(Some(original), Some(at)).unwrap();
    assert_eq!(moved.to_string(), "2026-03-08T09:00/2026-03-08T10:00");
    assert_eq!(planned_start(Some(&moved)), Some(at));
    assert_eq!(
        planned_end(Some(&moved)),
        Some(instant("2026-03-08T14:00:00Z"))
    );
    assert_eq!(moved.duration(), Some(Duration::hours(1)));
    assert_round_trip(moved);

    let resized = with_planned_end(Some(original), Some(instant("2026-03-08T14:00:00Z"))).unwrap();
    assert_eq!(resized.to_string(), "2026-03-07T09:00/2026-03-08T10:00");
    assert_eq!(resized.duration(), Some(Duration::hours(24)));
    assert_round_trip(resized);
}
