//! A calendar resource that does not read cleanly is held: sync leaves it as it
//! is, reports it and exits 2, and while it is held reads no event as deleted
//! (ics_schedule_spec.md, VEVENT-only integration; process.md, Plans).

use std::fs;

use clearhead_core::workspace::parse_actions;
use predicates::prelude::PredicateBooleanExt;
use predicates::str::contains;

mod common;
use common::{ROOT_ID, TestEnv, snapshot_tree};

const KEEP: &str = "01951111-0000-7000-8000-0000000000a1";
const OTHER: &str = "01951111-0000-7000-8000-0000000000a2";
const HABIT: &str = "01951111-0000-7000-8000-0000000000a3";

/// A way a calendar file stops reading cleanly, named for the test output.
type Breakage = (&'static str, fn(&str) -> String);

const BREAKAGES: [Breakage; 4] = [
    // One line ending in a bare LF inside a CRLF file: the UID line that
    // follows becomes part of SUMMARY's value.
    ("a bare LF hides the UID", |ics| {
        let line = ics
            .lines()
            .find(|line| line.starts_with("SUMMARY"))
            .unwrap();
        ics.replacen(&format!("{line}\r\n"), &format!("{line}\n"), 1)
    }),
    ("no UID", |ics| without(ics, "UID")),
    ("no SUMMARY", |ics| without(ics, "SUMMARY")),
    ("does not parse", |ics| ics.replace("END:VEVENT\r\n", "")),
];

fn without(ics: &str, property: &str) -> String {
    ics.split_inclusive("\r\n")
        .filter(|line| {
            !line.starts_with(&format!("{property}:")) && !line.starts_with(&format!("{property};"))
        })
        .collect()
}

fn sync(env: &TestEnv) -> assert_cmd::assert::Assert {
    env.command().args(["sync", "calendar"]).assert()
}

#[test]
fn a_one_off_whose_event_does_not_read_cleanly_stays_scheduled_while_the_rest_syncs() {
    for (case, break_it) in BREAKAGES {
        let env = TestEnv::new();
        env.declare_root();
        let actions = env.data_dir.join("charters/next.actions");
        env.write_actions(
            "next.actions",
            &format!(
                "[ ] Keep my block @2026-04-20T10:00:00+00:00/2026-04-20T11:00:00+00:00 #{KEEP}\n[ ] Other @2026-04-21T10:00:00+00:00/2026-04-21T11:00:00+00:00 #{OTHER}\n"
            ),
        );
        sync(&env).success();
        let resource = env.root_plans().join(format!("{KEEP}.ics"));
        let original = fs::read_to_string(&resource).unwrap();
        let broken = break_it(&original);
        assert_ne!(broken, original, "{case}");
        fs::write(&resource, &broken).unwrap();
        // A safe edit elsewhere still syncs.
        let renamed = fs::read_to_string(&actions)
            .unwrap()
            .replace("Other", "Other renamed");
        fs::write(&actions, &renamed).unwrap();

        let before = snapshot_tree(&env.data_dir);
        env.command()
            .args(["sync", "calendar", "--dry-run"])
            .assert()
            .code(2)
            .stderr(contains("held").and(contains(format!("{KEEP}.ics"))));
        assert_eq!(snapshot_tree(&env.data_dir), before, "{case}: dry run");

        sync(&env)
            .code(2)
            .stderr(contains("held").and(contains(format!("{KEEP}.ics"))));
        assert_eq!(fs::read_to_string(&actions).unwrap(), renamed, "{case}");
        assert_eq!(fs::read_to_string(&resource).unwrap(), broken, "{case}");
        let other = fs::read_to_string(env.root_plans().join(format!("{OTHER}.ics"))).unwrap();
        assert!(other.contains("SUMMARY:Other renamed"), "{case}: {other}");

        let held = snapshot_tree(&env.data_dir);
        sync(&env).code(2);
        assert_eq!(snapshot_tree(&env.data_dir), held, "{case}: second run");

        // Once the file reads cleanly again, nothing was lost.
        fs::write(&resource, &original).unwrap();
        sync(&env).success();
        let parsed = parse_actions(&fs::read_to_string(&actions).unwrap()).unwrap();
        assert!(parsed[0].planned.is_some(), "{case}: {parsed:?}");
    }
}

#[test]
fn a_habit_whose_series_does_not_read_cleanly_stays_open_and_is_not_written_again() {
    for (case, break_it) in BREAKAGES {
        let env = TestEnv::new();
        env.declare_root();
        let habits = format!("[ ] Review @2026-11-09T09:15:00+00:00 R:FREQ=DAILY #{HABIT}\n");
        env.write_actions("next.habits.actions", &habits);
        env.write_actions(
            "next.actions",
            &format!("[ ] Other @2026-04-21T10:00:00+00:00/2026-04-21T11:00:00+00:00 #{OTHER}\n"),
        );
        sync(&env).success();
        let resource = env.data_dir.join(format!("plans/{ROOT_ID}/{HABIT}.ics"));
        let broken = break_it(&fs::read_to_string(&resource).unwrap());
        fs::write(&resource, &broken).unwrap();

        let before = snapshot_tree(&env.data_dir);
        sync(&env)
            .code(2)
            .stderr(contains("held").and(contains(format!("{HABIT}.ics"))));
        assert_eq!(snapshot_tree(&env.data_dir), before, "{case}");
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
            habits,
            "{case}"
        );
    }
}

#[test]
fn doctor_reports_a_held_calendar_file_as_an_error() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.actions",
        &format!(
            "[ ] Keep my block @2026-04-20T10:00:00+00:00/2026-04-20T11:00:00+00:00 #{KEEP}\n[ ] Other @2026-04-21T10:00:00+00:00/2026-04-21T11:00:00+00:00 #{OTHER}\n"
        ),
    );
    sync(&env).success();
    let resource = env.root_plans().join(format!("{KEEP}.ics"));
    fs::write(
        &resource,
        without(&fs::read_to_string(&resource).unwrap(), "UID"),
    )
    .unwrap();

    env.command().arg("doctor").assert().code(2).stdout(
        contains(format!("{KEEP}.ics"))
            .and(contains("has no UID"))
            .and(contains("sync holds")),
    );
}
