//! Calendar kind changes (process.md, Kind changes and identity): an event
//! that gains or loses its recurrence is proposed, never applied silently.

mod common;

use std::fs;
use std::path::PathBuf;

use common::{TestEnv, snapshot_tree};
use predicates::str::contains;

const ACTION: &str = "01951111-0000-7000-8000-0000000000a1";
const CHILD: &str = "01951111-0000-7000-8000-0000000000a2";
const WAITING: &str = "01951111-0000-7000-8000-0000000000a3";
const OTHER: &str = "01951111-0000-7000-8000-0000000000a4";
const HABIT: &str = "01951111-0000-7000-8000-000000000091";

/// A synced one-off Dentist (with a child, a dependent and another one-off
/// beside it) whose event the phone then made weekly.
fn one_off_made_recurring() -> (TestEnv, PathBuf) {
    let env = TestEnv::new();
    env.write_actions(
        "next.actions",
        &format!(
            "[ ] Dentist @2026-11-10T09:00:00Z/2026-11-10T10:00:00Z !2 +health #{ACTION}\n  >[ ] Bring the card #{CHILD}\n[ ] Pay the bill <#{ACTION} #{WAITING}\n[ ] Haircut @2026-11-12T09:00:00Z/2026-11-12T10:00:00Z #{OTHER}\n"
        ),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let path = env.data_dir.join(format!("plans/next/{ACTION}.ics"));
    let one_off = fs::read_to_string(&path).unwrap();
    assert!(one_off.contains("BEGIN:VEVENT"), "{one_off}");
    fs::write(
        &path,
        one_off.replacen(
            "\r\nSUMMARY:",
            "\r\nRRULE:FREQ=WEEKLY;COUNT=4\r\nSUMMARY:",
            1,
        ),
    )
    .unwrap();
    (env, path)
}

/// A synced Habit with one open occurrence, whose event then lost its RRULE.
fn habit_made_one_off() -> (TestEnv, PathBuf) {
    let env = TestEnv::new();
    env.write_actions(
        "next.habits.actions",
        &format!(
            "[ ] Review @2026-11-09T09:00Z/2026-11-09T10:00Z R:FREQ=DAILY;COUNT=3 !1 +work #{HABIT}\n  >[ ] Clear the inbox #01951111-0000-7000-8000-000000000092\n"
        ),
    );
    env.write_actions("next.actions", "");
    env.command().args(["sync", "calendar"]).assert().success();
    clearhead_cli::filesystem::habits::apply_habits(
        &env.data_dir,
        "2026-11-09T12:00:00Z".parse().unwrap(),
        100,
        false,
    )
    .unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    let path = env.data_dir.join(format!("plans/next/{HABIT}.ics"));
    let series = fs::read_to_string(&path).unwrap();
    let single: String = series
        .lines()
        .filter(|line| !line.starts_with("RRULE:"))
        .map(|line| format!("{line}\r\n"))
        .collect();
    assert_ne!(single.len(), series.len());
    fs::write(&path, single).unwrap();
    (env, path)
}

/// Sync (and the dry run) exit 2, printing `expected`, and change nothing.
fn assert_deferred(env: &TestEnv, expected: &[&str]) {
    let before = snapshot_tree(&env.data_dir);
    for args in [
        &["sync", "calendar", "--dry-run"][..],
        &["sync", "calendar"],
    ] {
        let mut assert = env.command().args(args).assert().code(2);
        for text in expected {
            assert = assert.stdout(contains(*text));
        }
        assert.stderr(contains("kind change"));
        assert_eq!(snapshot_tree(&env.data_dir), before, "{args:?}");
    }
}

#[test]
fn a_one_off_made_recurring_is_proposed_with_its_effects_and_deferred() {
    let (env, path) = one_off_made_recurring();
    let recurring = fs::read_to_string(&path).unwrap();
    assert_deferred(
        &env,
        &[
            "one-off → recurring",
            &format!("Dentist #{ACTION}"),
            "R:FREQ=WEEKLY;COUNT=4",
            &format!("Bring the card #{CHILD}"),
            &format!("Pay the bill #{WAITING}"),
            "state not started, priority 2",
            "+health",
        ],
    );
    assert_eq!(fs::read_to_string(&path).unwrap(), recurring);
    let action = clearhead_cli::filesystem::load_domain_model(&env.data_dir)
        .unwrap()
        .all_actions()
        .into_iter()
        .find(|action| action.id.to_string() == ACTION)
        .unwrap()
        .clone();
    assert!(action.plan_id.is_some() && action.planned.is_some());
    assert!(!env.data_dir.join("charters/next.habits.actions").exists());
}

#[test]
fn a_habit_whose_event_lost_its_recurrence_is_proposed_and_deferred() {
    let (env, _) = habit_made_one_off();
    // A local rename waits too: nothing changes on either side.
    let habits = env.data_dir.join("charters/next.habits.actions");
    let renamed = fs::read_to_string(&habits)
        .unwrap()
        .replace("Review", "Weekly review");
    fs::write(&habits, renamed).unwrap();
    assert_deferred(
        &env,
        &[
            "recurring → one-off",
            &format!("Weekly review #{HABIT}"),
            "@2026-11-09T09:00:00Z/2026-11-09T10:00:00Z",
            "Clear the inbox",
            "priority 1",
            "+work",
            "becomes the one-off",
        ],
    );
}

#[test]
fn other_events_still_sync_beside_a_deferred_kind_change() {
    let (env, _) = one_off_made_recurring();
    let other = env.data_dir.join(format!("plans/next/{OTHER}.ics"));
    let renamed = fs::read_to_string(&other)
        .unwrap()
        .replace("SUMMARY:Haircut", "SUMMARY:Barber");
    fs::write(&other, renamed).unwrap();
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .code(2)
        .stdout(contains(format!(
            "pull calendar → action title: Haircut #{OTHER}"
        )));
    assert!(
        fs::read_to_string(env.data_dir.join("charters/next.actions"))
            .unwrap()
            .contains("Barber")
    );
}
