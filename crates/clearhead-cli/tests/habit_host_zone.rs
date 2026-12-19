//! A time written without a zone is in the sync host's zone (platform
//! Decision 77): sync writes an unzoned Habit to the calendar with the host's
//! TZID and its VTIMEZONE, and the Habit's text and occurrence ids stay as
//! they are.

mod common;

use std::fs;
use std::path::PathBuf;

use common::{ROOT_ID, TestEnv, snapshot_tree};
use predicates::str::contains;

const SERIES: &str = "01951111-0000-7000-8000-000000000093";
const LA: &str = "America/Los_Angeles";

fn habit(env: &TestEnv) -> (PathBuf, String) {
    env.declare_root();
    let text = format!("[ ] Review @2026-11-09T12:00 R:FREQ=DAILY;COUNT=3 #{SERIES}\n");
    env.write_actions("next.habits.actions", &text);
    (
        env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics")),
        text,
    )
}

fn run(env: &TestEnv, zone: Option<&str>, args: &[&str]) -> String {
    let mut command = env.command();
    if let Some(zone) = zone {
        command.env("TZ", zone);
    }
    let output = command
        .args(args)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    String::from_utf8(output).unwrap()
}

fn assert_stable(env: &TestEnv, zone: Option<&str>) {
    let before = snapshot_tree(&env.data_dir);
    let mut command = env.command();
    if let Some(zone) = zone {
        command.env("TZ", zone);
    }
    command
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

fn assert_in_host_zone(resource: &str) {
    assert!(
        resource.contains("DTSTART;TZID=America/Los_Angeles:20261109T120000\r\n"),
        "{resource}"
    );
    assert!(
        resource.contains("BEGIN:VTIMEZONE\r\nTZID:America/Los_Angeles\r\n"),
        "{resource}"
    );
    assert!(resource.contains("BYDAY=2SU;BYMONTH=3\r\n"), "{resource}");
    assert!(resource.contains("BYDAY=1SU;BYMONTH=11\r\n"), "{resource}");
}

fn occurrence_ids(env: &TestEnv) -> Vec<String> {
    let text = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap_or_default();
    let mut ids: Vec<String> = text
        .lines()
        .filter_map(|line| line.rsplit_once('#').map(|(_, id)| id.trim().to_owned()))
        .collect();
    ids.sort();
    ids
}

#[test]
fn an_unzoned_habit_goes_to_the_calendar_in_the_host_zone() {
    let env = TestEnv::new();
    let (path, text) = habit(&env);

    run(&env, Some(LA), &["sync", "calendar"]);

    assert_in_host_zone(&fs::read_to_string(&path).unwrap());
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        text
    );
    assert_stable(&env, Some(LA));
}

#[test]
fn a_host_whose_zone_has_no_name_still_writes_a_floating_time() {
    let env = TestEnv::new();
    let (path, _) = habit(&env);

    run(&env, Some("UTC0"), &["sync", "calendar"]);

    let resource = fs::read_to_string(&path).unwrap();
    assert!(
        resource.contains("DTSTART:20261109T120000\r\n"),
        "{resource}"
    );
    assert!(!resource.contains("VTIMEZONE"), "{resource}");
}

#[test]
fn a_floating_series_takes_the_host_zone_and_keeps_its_occurrence_ids() {
    let env = TestEnv::new();
    let (path, text) = habit(&env);
    run(&env, Some("UTC0"), &["sync", "calendar"]);
    run(&env, Some(LA), &["apply", "habits"]);
    let ids = occurrence_ids(&env);
    assert_eq!(ids.len(), 3);

    run(&env, Some(LA), &["sync", "calendar"]);

    assert_in_host_zone(&fs::read_to_string(&path).unwrap());
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        text
    );
    run(&env, Some(LA), &["apply", "habits"]);
    assert_eq!(occurrence_ids(&env), ids);
    assert_stable(&env, Some(LA));
}

#[test]
fn a_phone_move_in_the_host_zone_lands_as_an_unzoned_time() {
    let env = TestEnv::new();
    let (path, _) = habit(&env);
    run(&env, Some(LA), &["sync", "calendar"]);
    run(&env, Some(LA), &["apply", "habits"]);
    let source = fs::read_to_string(&path).unwrap();
    fs::write(
        &path,
        source.replace(
            "END:VCALENDAR",
            &format!(
                "BEGIN:VEVENT\r\nUID:{SERIES}\r\nDTSTAMP:20261101T000000Z\r\nRECURRENCE-ID;TZID={LA}:20261110T120000\r\nDTSTART;TZID={LA}:20261110T090000\r\nDTEND;TZID={LA}:20261110T093000\r\nSUMMARY:Review\r\nEND:VEVENT\r\nEND:VCALENDAR"
            ),
        ),
    )
    .unwrap();

    run(&env, Some(LA), &["sync", "calendar"]);

    let occurrences = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
    assert!(
        occurrences.contains("@2026-11-10T09:00/2026-11-10T09:30 "),
        "{occurrences}"
    );
    assert_stable(&env, Some(LA));
}

#[test]
fn a_local_move_of_an_unzoned_occurrence_goes_to_the_calendar_in_the_host_zone() {
    let env = TestEnv::new();
    let (path, _) = habit(&env);
    run(&env, Some(LA), &["sync", "calendar"]);
    run(&env, Some(LA), &["apply", "habits"]);
    let occurrences = env.data_dir.join("charters/next.actions");
    let text = fs::read_to_string(&occurrences).unwrap();
    assert!(text.contains("@2026-11-10T12:00 "), "{text}");
    fs::write(
        &occurrences,
        text.replace("@2026-11-10T12:00 ", "@2026-11-10T09:00/2026-11-10T09:30 "),
    )
    .unwrap();

    run(&env, Some(LA), &["sync", "calendar"]);

    let resource = fs::read_to_string(&path).unwrap();
    for line in [
        format!("DTSTART;TZID={LA}:20261110T090000\r\n"),
        format!("DTEND;TZID={LA}:20261110T093000\r\n"),
    ] {
        assert!(resource.contains(&line), "{resource}");
    }
    assert!(!resource.contains("DTSTART:20261110"), "{resource}");
    assert_stable(&env, Some(LA));
}

#[test]
fn a_series_made_on_the_phone_in_the_host_zone_becomes_an_unzoned_habit() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions("next.actions", "");
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/phone.ics"));
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(
        &path,
        format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Phone//EN\r\nBEGIN:VEVENT\r\nUID:standup@phone\r\nDTSTAMP:20261101T000000Z\r\nSUMMARY:Standup\r\nDTSTART;TZID={LA}:20261109T090000\r\nDTEND;TZID={LA}:20261109T091500\r\nRRULE:FREQ=DAILY;COUNT=3\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
        ),
    )
    .unwrap();

    run(&env, Some(LA), &["sync", "calendar"]);

    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert!(
        habits.contains("Standup @2026-11-09T09:00/2026-11-09T09:15 R:FREQ=DAILY;COUNT=3 "),
        "{habits}"
    );
    run(&env, Some(LA), &["apply", "habits"]);
    assert_eq!(occurrence_ids(&env).len(), 3);
    assert_stable(&env, Some(LA));
}

/// A host's zone change: a move across zones, and a rename of the same zone.
const CHANGES: [(&str, &str); 2] = [(LA, "America/New_York"), ("US/Pacific", LA)];

fn assert_only_zone(resource: &str, from: &str, to: &str) {
    assert!(
        resource.contains(&format!("BEGIN:VTIMEZONE\r\nTZID:{to}\r\n")),
        "{resource}"
    );
    assert!(!resource.contains(&format!("TZID={from}:")), "{resource}");
    assert!(
        !resource.contains(&format!("TZID:{from}\r\n")),
        "{resource}"
    );
}

#[test]
fn a_series_keeps_its_wall_time_when_the_host_zone_changes() {
    for (from, to) in CHANGES {
        let env = TestEnv::new();
        let (path, text) = habit(&env);
        run(&env, Some(from), &["sync", "calendar"]);

        let output = run(&env, Some(to), &["sync", "calendar"]);

        assert!(output.contains(", 0 conflict."), "{from} to {to}: {output}");
        let resource = fs::read_to_string(&path).unwrap();
        assert!(
            resource.contains(&format!("DTSTART;TZID={to}:20261109T120000\r\n")),
            "{resource}"
        );
        assert_only_zone(&resource, from, to);
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
            text
        );
        assert_stable(&env, Some(to));
    }
}

#[test]
fn a_moved_occurrence_keeps_its_wall_time_when_the_host_zone_changes() {
    for (from, to) in CHANGES {
        let env = TestEnv::new();
        let (path, _) = habit(&env);
        run(&env, Some(from), &["sync", "calendar"]);
        run(&env, Some(from), &["apply", "habits"]);
        let occurrences = env.data_dir.join("charters/next.actions");
        let text = fs::read_to_string(&occurrences).unwrap();
        fs::write(
            &occurrences,
            text.replace("@2026-11-10T12:00 ", "@2026-11-10T09:00/2026-11-10T09:30 "),
        )
        .unwrap();
        run(&env, Some(from), &["sync", "calendar"]);

        let output = run(&env, Some(to), &["sync", "calendar"]);

        assert!(output.contains(", 0 conflict."), "{from} to {to}: {output}");
        let moved = fs::read_to_string(&occurrences).unwrap();
        assert!(
            moved.contains("@2026-11-10T09:00/2026-11-10T09:30 "),
            "{from} to {to}: {moved}"
        );
        let resource = fs::read_to_string(&path).unwrap();
        assert!(
            resource.contains(&format!("DTSTART;TZID={to}:20261110T090000\r\n")),
            "{resource}"
        );
        assert_only_zone(&resource, from, to);
        assert_stable(&env, Some(to));
    }
}

#[test]
fn a_waiting_move_keeps_its_occurrence_when_the_host_zone_changes() {
    for (from, to) in CHANGES {
        let env = TestEnv::new();
        let (path, _) = habit(&env);
        run(&env, Some(from), &["sync", "calendar"]);
        let source = fs::read_to_string(&path).unwrap();
        fs::write(
            &path,
            source.replace(
                "END:VCALENDAR",
                &format!(
                    "BEGIN:VEVENT\r\nUID:{SERIES}\r\nDTSTAMP:20261101T000000Z\r\nRECURRENCE-ID;TZID={from}:20261111T120000\r\nDTSTART;TZID={from}:20261111T090000\r\nDTEND;TZID={from}:20261111T093000\r\nSUMMARY:Review\r\nEND:VEVENT\r\nEND:VCALENDAR"
                ),
            ),
        )
        .unwrap();
        run(&env, Some(from), &["sync", "calendar"]);

        let output = run(&env, Some(to), &["sync", "calendar"]);

        assert!(!output.contains("dropped"), "{from} to {to}: {output}");
        assert!(!output.contains("held"), "{from} to {to}: {output}");
        run(&env, Some(to), &["apply", "habits"]);
        let occurrences = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
        assert!(
            occurrences.contains("@2026-11-11T09:00/2026-11-11T09:30 "),
            "{from} to {to}: {occurrences}"
        );
        assert_only_zone(&fs::read_to_string(&path).unwrap(), from, to);
        assert_stable(&env, Some(to));
    }
}
