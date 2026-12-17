//! Calendar sync that cannot decide leaves the choice to a person, and doctor
//! says so with the command that makes it (doctor.md, Agrees). Doctor runs on
//! the machine it is asked on: only a machine whose own sync left something
//! undecided reports it (=sync-conflicts-in-doctor).

mod common;

use std::fs;
use std::path::PathBuf;

use chrono::{DateTime, Local};
use common::{ROOT_ID, TestEnv, snapshot_tree};

const ACTION: &str = "01951111-0000-7000-8000-0000000000a1";
const HABIT: &str = "01951111-0000-7000-8000-000000000091";
const AGREED: &str = " @2037-01-05T09:00:00Z/2037-01-05T10:00:00Z";
const MOVED_HERE: &str = " @2037-01-07T09:00:00Z/2037-01-07T10:00:00Z";

fn sync(env: &TestEnv, args: &[&str]) -> assert_cmd::assert::Assert {
    env.command().args(["sync", "calendar"]).args(args).assert()
}

fn doctor(env: &TestEnv) -> String {
    let output = env.command().arg("doctor").output().unwrap();
    assert!(output.stderr.is_empty(), "{output:?}");
    String::from_utf8(output.stdout).unwrap()
}

/// Doctor's findings about calendar sync, if any.
fn reports_undecided(report: &str) -> bool {
    report.contains("calendar-")
}

fn assert_reports(report: &str, expected: &[&str]) {
    for text in expected {
        assert!(report.contains(text), "missing {text:?} in:\n{report}");
    }
}

fn local(utc: &str) -> String {
    let time: DateTime<Local> = DateTime::parse_from_rfc3339(utc).unwrap().into();
    time.format("%Y-%m-%dT%H:%M").to_string()
}

/// One Action both sides agree on, and its event.
fn agreed_action(component: &str) -> (TestEnv, PathBuf) {
    let env = TestEnv::new();
    env.declare_root();
    env.write_config(&format!(r#"{{"plan_component":"{component}"}}"#));
    write_action(&env, AGREED);
    sync(&env, &[]).success();
    let event = env.data_dir.join(format!("plans/{ROOT_ID}/{ACTION}.ics"));
    (env, event)
}

fn write_action(env: &TestEnv, schedule: &str) {
    env.write_actions(
        "next.actions",
        &format!("[ ] Buy soap{schedule} #{ACTION}\n"),
    );
}

/// The calendar moves the event a day, keeping its length.
fn calendar_moves(event: &PathBuf) {
    let source = fs::read_to_string(event).unwrap();
    let moved = source.replace("20370105T", "20370106T");
    assert_ne!(moved, source);
    fs::write(event, moved).unwrap();
}

/// Both sides moved the Action's block, and sync left it undecided.
fn conflicted(component: &str) -> (TestEnv, PathBuf) {
    let (env, event) = agreed_action(component);
    write_action(&env, MOVED_HERE);
    calendar_moves(&event);
    sync(&env, &[]).code(2);
    (env, event)
}

#[test]
fn doctor_names_each_conflicting_field_with_both_values_and_the_commands() {
    for component in ["vevent", "vtodo"] {
        let (env, _) = conflicted(component);
        let before = snapshot_tree(&env.data_dir);

        let report = doctor(&env);

        assert_reports(
            &report,
            &[
                "[next.actions] calendar-conflict",
                "Buy soap",
                &format!(
                    "start: {} here, {} on the calendar",
                    local("2037-01-07T09:00:00Z"),
                    local("2037-01-06T09:00:00Z")
                ),
                &format!("clearhead sync calendar --conflict action --action '#{ACTION}'"),
                &format!("clearhead sync calendar --conflict calendar --action '#{ACTION}'"),
            ],
        );
        assert!(!report.contains("violations ("), "{report}");
        assert_eq!(snapshot_tree(&env.data_dir), before, "doctor only reads");
    }
}

#[test]
fn an_action_without_a_schedule_is_shown_against_the_event_it_kept() {
    let (env, event) = agreed_action("vevent");
    write_action(&env, "");
    calendar_moves(&event);
    sync(&env, &[]).code(2);

    assert_reports(
        &doctor(&env),
        &[&format!(
            "start: none here, {} on the calendar",
            local("2037-01-06T09:00:00Z")
        )],
    );
}

#[test]
fn the_command_doctor_gives_resolves_the_conflict_and_the_finding() {
    for side in ["action", "calendar"] {
        let (env, _) = conflicted("vevent");
        let command = format!("clearhead sync calendar --conflict {side} --action '#{ACTION}'");
        assert_reports(&doctor(&env), &[&command]);

        sync(
            &env,
            &["--conflict", side, "--action", &format!("#{ACTION}")],
        )
        .success();

        let report = doctor(&env);
        assert!(!reports_undecided(&report), "{side}: {report}");
    }
}

#[test]
fn fix_never_chooses_a_side() {
    let (env, _) = conflicted("vevent");
    let calendar_and_text = || {
        let mut tree = snapshot_tree(&env.data_dir);
        tree.retain(|path, _| path.starts_with("plans") || path.ends_with("next.actions"));
        tree
    };
    let before = calendar_and_text();

    let output = env.command().args(["doctor", "--fix"]).output().unwrap();

    assert_reports(
        &String::from_utf8(output.stdout).unwrap(),
        &["calendar-conflict"],
    );
    assert_eq!(calendar_and_text(), before);
}

/// Another machine syncs this workspace. Here nothing records an agreement, so
/// any edit waiting for that sync differs from its event without a conflict.
#[test]
fn a_machine_that_does_not_sync_reports_no_conflicts() {
    let (env, _) = agreed_action("vevent");
    fs::remove_dir_all(env.data_dir.join("sync")).unwrap();
    write_action(&env, MOVED_HERE);

    let report = doctor(&env);

    assert!(!reports_undecided(&report), "{report}");
}

/// A choice made by editing needs no sync before doctor believes it.
#[test]
fn a_conflict_settled_by_hand_is_no_longer_reported() {
    let (env, _) = conflicted("vevent");
    write_action(&env, " @2037-01-06T09:00:00Z/2037-01-06T10:00:00Z");

    let report = doctor(&env);

    assert!(!reports_undecided(&report), "{report}");
}

/// Catch-up writes the same store; it must not forget what sync left.
#[test]
fn catch_up_keeps_what_sync_left_undecided() {
    let (env, _) = conflicted("vevent");
    env.write_actions(
        "next.habits.actions",
        &format!("[ ] Review @2026-11-09T09:00 R:FREQ=DAILY;COUNT=2 #{HABIT}\n"),
    );
    env.command().args(["apply", "habits"]).assert().success();

    assert_reports(&doctor(&env), &["calendar-conflict"]);
}

#[test]
fn a_habit_series_conflict_is_reported_against_its_habits_file() {
    let env = TestEnv::new();
    env.declare_root();
    let habit = |block: &str, body: &str| {
        format!("[ ] Review ${body}$ @{block} R:FREQ=DAILY;COUNT=3 #{HABIT}\n")
    };
    env.write_actions("next.habits.actions", &habit("2026-11-09T09:00", "Base"));
    sync(&env, &[]).success();
    env.write_actions("next.habits.actions", &habit("2026-11-10T09:00", "Local"));
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{HABIT}.ics"));
    let series = fs::read_to_string(&path).unwrap();
    fs::write(
        &path,
        series
            .replace("DESCRIPTION:Base", "DESCRIPTION:Phone")
            .replace("DTSTART:20261109T090000", "DTSTART:20261111T090000"),
    )
    .unwrap();
    sync(&env, &[]).code(2);

    assert_reports(
        &doctor(&env),
        &[
            "[next.habits.actions] calendar-conflict",
            "description: \"Local\" here, \"Phone\" on the calendar",
            "block: @2026-11-10T09:00",
            "@2026-11-11T09:00",
            &format!("--conflict action --action '#{HABIT}'"),
        ],
    );
}

#[test]
fn a_deferred_kind_change_is_reported_with_its_answers() {
    let (env, event) = agreed_action("vevent");
    let one_off = fs::read_to_string(&event).unwrap();
    fs::write(
        &event,
        one_off.replacen(
            "\r\nSUMMARY:",
            "\r\nRRULE:FREQ=WEEKLY;COUNT=4\r\nSUMMARY:",
            1,
        ),
    )
    .unwrap();
    sync(&env, &[]).code(2);

    assert_reports(
        &doctor(&env),
        &[
            "[next.actions] calendar-kind-change",
            "Buy soap",
            "one-off → recurring",
            &format!("clearhead sync calendar --accept '#{ACTION}'"),
            &format!("clearhead sync calendar --revert '#{ACTION}'"),
        ],
    );

    sync(&env, &["--revert", &format!("#{ACTION}")]).success();
    let report = doctor(&env);
    assert!(!reports_undecided(&report), "{report}");
}

/// Doctor still finishes, and says what it could not compare.
#[test]
fn an_undecided_item_doctor_cannot_compare_is_not_silent() {
    let (env, _) = conflicted("vevent");
    fs::remove_dir_all(env.data_dir.join("plans")).unwrap();

    assert_reports(
        &doctor(&env),
        &[
            "[sync/plans.json] calendar-not-compared",
            "1 item",
            "plans vdir is missing",
        ],
    );
}

#[test]
fn an_unreadable_sync_record_is_reported_without_a_count() {
    let (env, _) = conflicted("vevent");
    env.write_text("sync/plans.json", "{ bad");

    let report = doctor(&env);

    assert_reports(
        &report,
        &[
            "[sync/plans.json] calendar-not-compared",
            "cannot tell what the last calendar sync here left undecided",
        ],
    );
    assert!(!report.contains("0 item"), "{report}");
}
