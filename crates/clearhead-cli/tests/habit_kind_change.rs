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

fn habit_occurrences(env: &TestEnv, habit: &str) -> Vec<clearhead_core::Action> {
    clearhead_cli::filesystem::load_domain_model(&env.data_dir)
        .unwrap()
        .all_actions()
        .into_iter()
        .filter(|a| {
            a.native_occurrence
                .as_ref()
                .is_some_and(|o| o.habit_id.to_string() == habit)
        })
        .cloned()
        .collect()
}

fn first_occurrence(habit: &str, key: &str) -> uuid::Uuid {
    use clearhead_core::domain::habit_slots::{SlotKey, occurrence_id};
    occurrence_id(habit.parse().unwrap(), &key.parse::<SlotKey>().unwrap())
}

fn walk(dir: &std::path::Path) -> Vec<PathBuf> {
    let Ok(entries) = fs::read_dir(dir) else {
        return Vec::new();
    };
    entries
        .flatten()
        .flat_map(|entry| {
            let path = entry.path();
            if path.is_dir() {
                walk(&path)
            } else {
                vec![path]
            }
        })
        .collect()
}

fn assert_idle(env: &TestEnv) {
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn accepting_a_one_off_made_recurring_keeps_its_uuid_as_the_habit_id() {
    let (env, path) = one_off_made_recurring();
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{ACTION}")])
        .assert()
        .success()
        .stdout(contains(format!("Dentist #{ACTION}")));

    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert_eq!(habits.matches(&format!("#{ACTION}")).count(), 1, "{habits}");
    assert!(habits.contains("R:FREQ=WEEKLY;COUNT=4"), "{habits}");
    assert!(
        habits.contains(&format!("Bring the card #{CHILD}")),
        "{habits}"
    );
    let actions = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
    assert!(
        !actions.contains(ACTION) && !actions.contains(CHILD),
        "{actions}"
    );
    assert!(actions.contains("Haircut"), "{actions}");
    let sidecar = fs::read_to_string(env.data_dir.join("charters/.next.json")).unwrap();
    let sidecar: serde_json::Value = serde_json::from_str(&sidecar).unwrap();
    assert_eq!(sidecar["habits"][ACTION]["uid"], ACTION, "{sidecar}");
    assert!(
        fs::read_to_string(&path)
            .unwrap()
            .contains(&format!("UID:{ACTION}"))
    );
    let telemetry = walk(&env.state_dir)
        .into_iter()
        .filter(|path| path.extension().is_some_and(|e| e == "ndjson"))
        .map(|path| fs::read_to_string(path).unwrap())
        .collect::<String>();
    assert!(
        telemetry.contains(&format!(
            "\"event\":\"converted_to_habit\",\"habit_uuid\":\"{ACTION}\",\"converted_from\":\"{ACTION}\""
        )),
        "{telemetry}"
    );
    assert_idle(&env);

    clearhead_cli::filesystem::habits::apply_habits(
        &env.data_dir,
        "2026-11-18T12:00:00Z".parse().unwrap(),
        100,
        false,
    )
    .unwrap();
    let occurrences = habit_occurrences(&env, ACTION);
    assert_eq!(occurrences.len(), 2, "{occurrences:?}");
    for occurrence in &occurrences {
        let key = &occurrence
            .native_occurrence
            .as_ref()
            .unwrap()
            .occurrence_key;
        assert_ne!(occurrence.id.to_string(), ACTION);
        assert_eq!(occurrence.id, first_occurrence(ACTION, key));
    }
    env.command().args(["sync", "calendar"]).assert().success();
}

#[test]
fn an_action_waiting_on_the_converted_one_off_waits_on_its_first_occurrence() {
    let (env, _) = one_off_made_recurring();
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{ACTION}")])
        .assert()
        .success();
    let first = first_occurrence(ACTION, "U:2026-11-10T09:00:00Z");
    let waiting = |env: &TestEnv| {
        clearhead_cli::filesystem::load_domain_model(&env.data_dir)
            .unwrap()
            .all_actions()
            .into_iter()
            .find(|a| a.id.to_string() == WAITING)
            .unwrap()
            .clone()
    };
    assert_eq!(waiting(&env).depends_on(), vec![first]);

    clearhead_cli::filesystem::habits::apply_habits(
        &env.data_dir,
        "2026-11-11T12:00:00Z".parse().unwrap(),
        100,
        false,
    )
    .unwrap();
    assert_eq!(
        habit_occurrences(&env, ACTION)
            .iter()
            .map(|a| a.id)
            .collect::<Vec<_>>(),
        vec![first]
    );
    env.command()
        .args(["complete", "action", &format!("#{first}"), "--cascade"])
        .assert()
        .success();
    let model = clearhead_cli::filesystem::load_domain_model(&env.data_dir).unwrap();
    let all = model.all_actions();
    let predecessors_closed = waiting(&env).depends_on().iter().all(|id| {
        all.iter()
            .find(|a| a.id == *id)
            .is_some_and(|a| a.state.is_terminal())
    });
    assert!(predecessors_closed, "Pay the bill is still waiting");
}

#[test]
fn reverting_a_one_off_made_recurring_restores_its_event_and_changes_nothing_here() {
    let (env, path) = one_off_made_recurring();
    let actions = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
    env.command()
        .args([
            "sync",
            "calendar",
            "--revert",
            &format!("urn:uuid:{ACTION}"),
        ])
        .assert()
        .success()
        .stdout(contains(format!("Dentist #{ACTION}")));
    let event = fs::read_to_string(&path).unwrap();
    assert!(!event.contains("RRULE"), "{event}");
    assert!(event.contains("SUMMARY:Dentist"), "{event}");
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap(),
        actions
    );
    assert!(!env.data_dir.join("charters/next.habits.actions").exists());
    assert_idle(&env);
}

#[test]
fn accept_all_accepts_every_one_off_made_recurring() {
    let (env, _) = one_off_made_recurring();
    let other = env.data_dir.join(format!("plans/next/{OTHER}.ics"));
    let one_off = fs::read_to_string(&other).unwrap();
    fs::write(
        &other,
        one_off.replacen(
            "\r\nSUMMARY:",
            "\r\nRRULE:FREQ=DAILY;COUNT=2\r\nSUMMARY:",
            1,
        ),
    )
    .unwrap();
    env.command()
        .args(["sync", "calendar", "--accept-all"])
        .assert()
        .success();
    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert!(
        habits.contains(ACTION) && habits.contains(OTHER),
        "{habits}"
    );
    assert_idle(&env);
}

#[test]
fn an_answer_that_names_no_proposal_is_refused_and_changes_nothing() {
    let (env, _) = one_off_made_recurring();
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{WAITING}")])
        .assert()
        .code(1)
        .stderr(contains(format!(
            "no kind-change proposal matches '#{WAITING}'"
        )));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn answering_a_recurring_to_one_off_change_is_not_yet_supported() {
    let (env, _) = habit_made_one_off();
    let before = snapshot_tree(&env.data_dir);
    for answer in ["--accept", "--revert"] {
        env.command()
            .args(["sync", "calendar", answer, &format!("#{HABIT}")])
            .assert()
            .code(1)
            .stderr(contains("not yet supported"));
    }
    env.command()
        .args(["sync", "calendar", "--accept-all"])
        .assert()
        .code(2)
        .stdout(contains("recurring → one-off"));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}
