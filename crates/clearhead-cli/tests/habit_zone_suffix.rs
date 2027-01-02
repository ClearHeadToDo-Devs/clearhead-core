//! A zone written in a Habit's text (`@2027-03-10T09:00[Asia/Tokyo]`) goes to
//! the calendar as that TZID, never the host's, and stays in the text when the
//! calendar moves it (platform Decision 81).

mod common;

use std::fs;

use common::{ROOT_ID, TestEnv, snapshot_tree};
use predicates::str::contains;

const SERIES: &str = "01951111-0000-7000-8000-000000000094";
const LA: &str = "America/Los_Angeles";
const HOST: &str = "Europe/Berlin";
const ONE_OFF: &str = "01951111-0000-7000-8000-000000000095";

fn run(env: &TestEnv, args: &[&str]) {
    env.command().env("TZ", HOST).args(args).assert().success();
}

fn stable(env: &TestEnv) {
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .env("TZ", HOST)
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

fn synced_habit(env: &TestEnv) -> (std::path::PathBuf, std::path::PathBuf, String) {
    env.declare_root();
    let text = format!("[ ] Review @2027-03-10T09:00[Asia/Tokyo] R:FREQ=DAILY;COUNT=3 #{SERIES}\n");
    env.write_actions("next.habits.actions", &text);
    run(env, &["sync", "calendar"]);
    (
        env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics")),
        env.data_dir.join("charters/next.habits.actions"),
        text,
    )
}

#[test]
fn a_zoned_habit_goes_to_the_calendar_in_its_own_zone() {
    let env = TestEnv::new();
    let (ics, habits, text) = synced_habit(&env);

    let resource = fs::read_to_string(&ics).unwrap();
    assert!(
        resource.contains("DTSTART;TZID=Asia/Tokyo:20270310T090000\r\n"),
        "{resource}"
    );
    assert!(
        resource.contains("BEGIN:VTIMEZONE\r\nTZID:Asia/Tokyo\r\n"),
        "{resource}"
    );
    assert!(!resource.contains(HOST), "{resource}");
    assert_eq!(fs::read_to_string(habits).unwrap(), text);

    let before = snapshot_tree(&env.data_dir);
    env.command()
        .env("TZ", HOST)
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn a_phone_move_in_another_zone_keeps_the_zone_in_the_text() {
    let env = TestEnv::new();
    let (ics, habits, _) = synced_habit(&env);
    let source = fs::read_to_string(&ics).unwrap();
    // The phone, in New York, moved the series an hour later: 01:00Z.
    fs::write(
        &ics,
        source.replace(
            "DTSTART;TZID=Asia/Tokyo:20270310T090000",
            "DTSTART;TZID=America/New_York:20270309T200000",
        ),
    )
    .unwrap();

    run(&env, &["sync", "calendar"]);

    let text = fs::read_to_string(habits).unwrap();
    assert!(text.contains("@2027-03-10T10:00[Asia/Tokyo] "), "{text}");
}

fn daily_la_habit(env: &TestEnv, block: &str) -> std::path::PathBuf {
    env.declare_root();
    env.write_actions(
        "next.habits.actions",
        &format!("[ ] Review @{block} R:FREQ=DAILY;COUNT=3 #{SERIES}\n"),
    );
    run(env, &["sync", "calendar"]);
    run(env, &["apply", "habits"]);
    env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics"))
}

#[test]
fn a_zoned_habits_occurrences_keep_the_zone_and_stay_in_sync() {
    let env = TestEnv::new();
    let ics = daily_la_habit(&env, "2026-11-09T09:00[America/Los_Angeles]");

    let occurrences = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
    assert!(
        occurrences.contains("@2026-11-10T09:00[America/Los_Angeles] "),
        "{occurrences}"
    );
    assert!(!occurrences.contains("-08:00"), "{occurrences}");

    run(&env, &["sync", "calendar"]);
    stable(&env);

    // A move on the calendar reaches its action, in the zone of the text.
    let source = fs::read_to_string(&ics).unwrap();
    fs::write(
        &ics,
        source.replace(
            "END:VCALENDAR",
            &format!(
                "BEGIN:VEVENT\r\nUID:{SERIES}\r\nDTSTAMP:20261101T000000Z\r\nRECURRENCE-ID;TZID={LA}:20261110T090000\r\nDTSTART;TZID={LA}:20261110T100000\r\nDTEND;TZID={LA}:20261110T103000\r\nSUMMARY:Review\r\nEND:VEVENT\r\nEND:VCALENDAR"
            ),
        ),
    )
    .unwrap();
    run(&env, &["sync", "calendar"]);
    let occurrences = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
    assert!(
        occurrences.contains(
            "@2026-11-10T10:00[America/Los_Angeles]/2026-11-10T10:30[America/Los_Angeles] "
        ),
        "{occurrences}"
    );
    stable(&env);
}

#[test]
fn a_one_off_with_a_zone_on_each_end_writes_each_end_in_its_zone() {
    for (block, end_tzid, end_wall) in [
        (
            "2027-03-10T12:00[America/Los_Angeles]/2027-03-11T16:00[Asia/Tokyo]",
            "Asia/Tokyo",
            "20270311T160000",
        ),
        (
            "2027-03-10T12:00[America/Los_Angeles]/2027-03-11T16:00",
            HOST,
            "20270311T160000",
        ),
    ] {
        let env = TestEnv::new();
        env.declare_root();
        env.write_actions("next.actions", &format!("[ ] Trip @{block} #{ONE_OFF}\n"));
        run(&env, &["sync", "calendar"]);
        let resource =
            fs::read_to_string(env.data_dir.join(format!("plans/{ROOT_ID}/{ONE_OFF}.ics")))
                .unwrap();
        assert!(
            resource.contains("DTSTART;TZID=America/Los_Angeles:20270310T120000\r\n"),
            "{resource}"
        );
        assert!(
            resource.contains(&format!("DTEND;TZID={end_tzid}:{end_wall}\r\n")),
            "{resource}"
        );
        for zone in [LA, end_tzid] {
            assert!(
                resource.contains(&format!("BEGIN:VTIMEZONE\r\nTZID:{zone}\r\n")),
                "{zone}: {resource}"
            );
        }
        stable(&env);
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap(),
            format!("[ ] Trip @{block} #{ONE_OFF}\n")
        );
    }
}

#[test]
fn a_habit_with_a_zone_on_each_end_writes_each_end_in_its_zone() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.habits.actions",
        &format!(
            "[ ] Trip @2027-03-10T12:00[America/Los_Angeles]/2027-03-11T16:00[Asia/Tokyo] R:FREQ=WEEKLY;COUNT=3 #{SERIES}\n"
        ),
    );
    run(&env, &["sync", "calendar"]);
    let resource =
        fs::read_to_string(env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics"))).unwrap();
    assert!(
        resource.contains("DTSTART;TZID=America/Los_Angeles:20270310T120000\r\n"),
        "{resource}"
    );
    assert!(
        resource.contains("DTEND;TZID=Asia/Tokyo:20270311T160000\r\n"),
        "{resource}"
    );
    assert!(
        resource.contains("BEGIN:VTIMEZONE\r\nTZID:Asia/Tokyo\r\n"),
        "{resource}"
    );
    stable(&env);
}
