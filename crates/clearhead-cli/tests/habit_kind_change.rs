//! Calendar kind changes (process.md, Kind changes and identity): an event
//! that gains or loses its recurrence is proposed, never applied silently.

mod common;

use std::fs;
use std::path::PathBuf;

use common::{ROOT_ID, TestEnv, WorkspaceTree, snapshot_tree};
use predicates::str::contains;

const ACTION: &str = "01951111-0000-7000-8000-0000000000a1";
const CHILD: &str = "01951111-0000-7000-8000-0000000000a2";
const WAITING: &str = "01951111-0000-7000-8000-0000000000a3";
const OTHER: &str = "01951111-0000-7000-8000-0000000000a4";
const HABIT: &str = "01951111-0000-7000-8000-000000000091";

fn one_off_made_recurring() -> (TestEnv, PathBuf) {
    one_off_made_recurring_on("2026-11-10")
}

/// A synced one-off Dentist on `day` (with a child, a dependent and another
/// one-off beside it) whose event the phone then made weekly.
fn one_off_made_recurring_on(day: &str) -> (TestEnv, PathBuf) {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.actions",
        &format!(
            "[ ] Dentist @{day}T09:00:00Z/{day}T10:00:00Z !2 +health #{ACTION}\n  >[ ] Bring the card #{CHILD}\n[ ] Pay the bill <#{ACTION} #{WAITING}\n[ ] Haircut @2026-11-12T09:00:00Z/2026-11-12T10:00:00Z #{OTHER}\n"
        ),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let path = make_weekly(&env);
    (env, path)
}

/// The phone makes the synced Dentist event weekly.
fn make_weekly(env: &TestEnv) -> PathBuf {
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{ACTION}.ics"));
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
    path
}

/// A synced Habit with one open occurrence, whose event then lost its RRULE.
fn habit_made_one_off() -> (TestEnv, PathBuf) {
    habit_made_one_off_after(Some("2026-11-09T12:00:00Z"))
}

const REVIEW: &str =
    "[ ] Review @2026-11-09T09:00Z/2026-11-09T10:00Z R:FREQ=DAILY;COUNT=3 !1 +work";
const INBOX: &str = "01951111-0000-7000-8000-000000000092";

/// A synced daily Habit (three slots from 2026-11-09, with a template step),
/// its occurrences generated up to `applied` if given, whose event then lost
/// its RRULE. The single event left stays at the series start.
fn habit_made_one_off_after(applied: Option<&str>) -> (TestEnv, PathBuf) {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.habits.actions",
        &format!("{REVIEW} #{HABIT}\n  >[ ] Clear the inbox #{INBOX}\n"),
    );
    env.write_actions("next.actions", "");
    env.command().args(["sync", "calendar"]).assert().success();
    if let Some(applied) = applied {
        clearhead_cli::filesystem::habits::apply_habits(
            &env.data_dir,
            applied.parse().unwrap(),
            100,
            false,
        )
        .unwrap();
        env.command().args(["sync", "calendar"]).assert().success();
    }
    let path = drop_recurrence(&env, HABIT);
    (env, path)
}

/// The phone makes a synced series a single event, as "does not repeat" does.
fn drop_recurrence(env: &TestEnv, uid: &str) -> PathBuf {
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{uid}.ics"));
    let series = fs::read_to_string(&path).unwrap();
    let single: String = series
        .lines()
        .filter(|line| !line.starts_with("RRULE:"))
        .map(|line| format!("{line}\r\n"))
        .collect();
    assert_ne!(single.len(), series.len());
    fs::write(&path, single).unwrap();
    path
}

/// Everything but the note sync keeps for doctor of what it left undecided.
fn without_undecided_note(env: &TestEnv) -> (WorkspaceTree, serde_json::Value) {
    let mut tree = snapshot_tree(&env.data_dir);
    let store = tree
        .remove(std::path::Path::new("sync/plans.json"))
        .flatten()
        .expect("the fixture was synced");
    let mut store: serde_json::Value = serde_json::from_slice(&store).unwrap();
    store.as_object_mut().unwrap().remove("undecided");
    (tree, store)
}

/// Sync (and the dry run) exit 2, printing `expected`, and change no text,
/// event or merge base.
fn assert_deferred(env: &TestEnv, expected: &[&str]) {
    let before = without_undecided_note(env);
    for args in [
        &["sync", "calendar", "--dry-run"][..],
        &["sync", "calendar"],
    ] {
        let mut assert = env.command().args(args).assert().code(2);
        for text in expected {
            assert = assert.stdout(contains(*text));
        }
        assert.stderr(contains("kind change"));
        assert_eq!(without_undecided_note(env), before, "{args:?}");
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
            "@2026-11-09T09:00Z/2026-11-09T10:00Z",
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
    let other = env.data_dir.join(format!("plans/{ROOT_ID}/{OTHER}.ics"));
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

fn accept(env: &TestEnv) {
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{ACTION}")])
        .assert()
        .success();
}

/// Doctor reports no error (exit 0), at most warnings (exit 1).
fn assert_doctor_finds_no_error(env: &TestEnv) {
    let output = env.std_command().arg("doctor").output().unwrap();
    assert!(
        matches!(output.status.code(), Some(0 | 1)),
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

fn occurrence_ids(env: &TestEnv) -> Vec<uuid::Uuid> {
    let mut occurrences = habit_occurrences(env, ACTION);
    occurrences.sort_by_key(|a| a.native_occurrence.as_ref().unwrap().occurrence_key.clone());
    occurrences.iter().map(|a| a.id).collect()
}

#[test]
fn accepting_a_future_one_off_made_recurring_creates_its_first_occurrence_at_once() {
    let (env, _) = one_off_made_recurring_on("2030-01-08");
    accept(&env);
    let first = first_occurrence(ACTION, "U:2030-01-08T09:00:00Z");
    assert_eq!(occurrence_ids(&env), vec![first]);
    let occurrence = action(&env, &first.to_string());
    assert_eq!(
        occurrence.planned.unwrap().to_string(),
        "2030-01-08T09:00Z/2030-01-08T10:00Z"
    );
    assert_eq!(action(&env, WAITING).depends_on(), vec![first]);
    assert_doctor_finds_no_error(&env);
    assert_idle(&env);

    // After the first slot, before the second: nothing left to generate.
    let before = snapshot_tree(&env.data_dir);
    let applied = clearhead_cli::filesystem::habits::apply_habits(
        &env.data_dir,
        "2030-01-09T12:00:00Z".parse().unwrap(),
        100,
        false,
    )
    .unwrap();
    assert_eq!(applied.occurrences, 0);
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn accepting_creates_only_the_first_occurrence_and_apply_habits_the_later_arrived_ones() {
    let (env, _) = one_off_made_recurring();
    accept(&env);
    let first = first_occurrence(ACTION, "U:2026-11-10T09:00:00Z");
    assert_eq!(occurrence_ids(&env), vec![first]);
    let steps: Vec<_> = clearhead_cli::filesystem::load_domain_model(&env.data_dir)
        .unwrap()
        .all_actions()
        .into_iter()
        .filter(|a| a.parent_id == Some(first))
        .map(|a| a.name.clone())
        .collect();
    assert_eq!(steps, vec!["Bring the card"]);
    assert_doctor_finds_no_error(&env);

    clearhead_cli::filesystem::habits::apply_habits(
        &env.data_dir,
        "2026-11-25T12:00:00Z".parse().unwrap(),
        100,
        false,
    )
    .unwrap();
    let second = first_occurrence(ACTION, "U:2026-11-17T09:00:00Z");
    let third = first_occurrence(ACTION, "U:2026-11-24T09:00:00Z");
    assert_eq!(occurrence_ids(&env), vec![first, second, third]);

    // Accept writes the lineage catch-up writes, but for the slot.
    let sidecar = sidecar(&env);
    let lineage = |id: uuid::Uuid| {
        let mut lineage = sidecar["actions"][id.to_string()]["occurrence"].clone();
        let fields = lineage.as_object_mut().expect("occurrence lineage");
        assert!(fields.remove("occurrence_key").is_some(), "{sidecar}");
        fields.remove("scheduled_at");
        lineage
    };
    assert_eq!(lineage(first), lineage(second));
}

#[test]
fn accepting_stamps_the_first_occurrence_from_a_named_template() {
    const STEP: &str = "01951111-0000-7000-8000-0000000000a5";
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.actions",
        &format!("[ ] Checkup @2030-01-08T09:00:00Z/2030-01-08T10:00:00Z #{ACTION}\n"),
    );
    env.write_actions(
        "templates/visit.actions",
        &format!("[ ] Fill the form #{STEP}\n"),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{ACTION}.ics"));
    let one_off = fs::read_to_string(&path).unwrap();
    assert!(!one_off.contains("DESCRIPTION"), "{one_off}");
    fs::write(
        &path,
        one_off.replacen(
            "\r\nSUMMARY:",
            "\r\nRRULE:FREQ=WEEKLY;COUNT=2\r\nDESCRIPTION:template: visit\r\nSUMMARY:",
            1,
        ),
    )
    .unwrap();
    accept(&env);
    let first = first_occurrence(ACTION, "U:2030-01-08T09:00:00Z");
    let steps: Vec<_> = clearhead_cli::filesystem::load_domain_model(&env.data_dir)
        .unwrap()
        .all_actions()
        .into_iter()
        .filter(|a| a.parent_id == Some(first))
        .map(|a| a.name.clone())
        .collect();
    assert_eq!(steps, vec!["Fill the form"]);
    assert_doctor_finds_no_error(&env);
    assert_idle(&env);
}

#[test]
fn an_action_waiting_on_the_converted_one_off_waits_on_its_first_occurrence() {
    let (env, _) = one_off_made_recurring();
    accept(&env);
    let first = first_occurrence(ACTION, "U:2026-11-10T09:00:00Z");
    let waiting = |env: &TestEnv| action(env, WAITING);
    assert_eq!(waiting(&env).depends_on(), vec![first]);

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
fn an_answer_can_name_its_proposal_by_alias() {
    let (env, path) = one_off_made_recurring();
    let file = env.data_dir.join("charters/next.actions");
    let text = fs::read_to_string(&file).unwrap();
    fs::write(&file, text.replacen("Dentist @", "Dentist =dentist @", 1)).unwrap();
    env.command()
        .args(["sync", "calendar", "--revert", "dentist"])
        .assert()
        .success();
    let event = fs::read_to_string(&path).unwrap();
    assert!(!event.contains("RRULE"), "{event}");
    assert_idle(&env);
}

#[test]
fn accept_all_accepts_every_one_off_made_recurring() {
    let (env, _) = one_off_made_recurring();
    let other = env.data_dir.join(format!("plans/{ROOT_ID}/{OTHER}.ics"));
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

fn action(env: &TestEnv, id: &str) -> clearhead_core::Action {
    clearhead_cli::filesystem::load_domain_model(&env.data_dir)
        .unwrap()
        .all_actions()
        .into_iter()
        .find(|a| a.id.to_string() == id)
        .unwrap_or_else(|| panic!("no Action #{id}"))
        .clone()
}

fn sidecar(env: &TestEnv) -> serde_json::Value {
    serde_json::from_str(&fs::read_to_string(env.data_dir.join("charters/.next.json")).unwrap())
        .unwrap()
}

fn plan_id(uid: &str) -> Option<uuid::Uuid> {
    Some(clearhead_core::workspace::calendar::ics::plan_id_from_ics_uid(uid))
}

#[test]
fn the_proposal_shows_where_the_newest_occurrence_moves() {
    let (env, _) = habit_made_one_off_after(Some("2026-11-11T12:00:00Z"));
    let newest = first_occurrence(HABIT, "U:2026-11-11T09:00:00Z");
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .code(2)
        .stdout(contains(format!(
            "open occurrence #{newest} (@2026-11-11T09:00Z/2026-11-11T10:00Z) becomes the one-off Action at @2026-11-09T09:00Z/2026-11-09T10:00Z, 2 older open occurrence(s) stay open"
        )));
}

#[test]
fn accepting_a_habit_made_one_off_completes_it_and_its_newest_occurrence_becomes_the_one_off() {
    let (env, path) = habit_made_one_off_after(Some("2026-11-11T12:00:00Z"));
    let slots = ["09", "10", "11"]
        .map(|day| first_occurrence(HABIT, &format!("U:2026-11-{day}T09:00:00Z")).to_string());
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{HABIT}")])
        .assert()
        .success()
        .stdout(contains(format!(
            "kind change accepted, Habit ended: Review #{HABIT}"
        )));

    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    let closed = REVIEW.replacen("[ ]", "[x]", 1);
    assert!(habits.starts_with(&closed), "{habits}");
    assert!(
        habits.contains(" %20") && habits.contains(&format!("Clear the inbox #{INBOX}")),
        "{habits}"
    );

    let one_off = action(&env, &slots[2]);
    assert!(one_off.native_occurrence.is_none(), "{one_off:?}");
    assert_eq!(one_off.plan_id, plan_id(HABIT));
    assert!(
        one_off
            .planned
            .unwrap()
            .to_string()
            .starts_with("2026-11-09T09:00"),
        "the block comes from the event: {:?}",
        one_off.planned
    );
    assert_eq!(sidecar(&env)["actions"][&slots[2]]["plan"]["uid"], HABIT);
    let older: Vec<_> = habit_occurrences(&env, HABIT)
        .into_iter()
        .map(|a| (a.id.to_string(), a.state))
        .collect();
    assert_eq!(
        older,
        vec![
            (slots[0].clone(), clearhead_core::ActionState::NotStarted),
            (slots[1].clone(), clearhead_core::ActionState::NotStarted),
        ]
    );
    assert!(!fs::read_to_string(&path).unwrap().contains("RRULE"));
    assert_idle(&env);
}

#[test]
fn accepting_a_habit_made_one_off_with_no_open_occurrence_keeps_the_habit_uuid() {
    let (env, _) = habit_made_one_off_after(None);
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{HABIT}")])
        .assert()
        .success();

    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert!(
        !habits.contains(HABIT) && !habits.contains(INBOX),
        "{habits}"
    );
    let one_off = action(&env, HABIT);
    assert_eq!(one_off.name, "Review");
    assert_eq!(one_off.plan_id, plan_id(HABIT));
    assert!(one_off.recurrence_rule.is_none(), "{one_off:?}");
    assert_eq!(one_off.priority, Some(1));
    assert_eq!(
        action(&env, INBOX).parent_id.map(|id| id.to_string()),
        Some(HABIT.to_owned())
    );
    let sidecar = sidecar(&env);
    assert_eq!(sidecar["actions"][HABIT]["plan"]["uid"], HABIT, "{sidecar}");
    assert!(sidecar["habits"].get(HABIT).is_none(), "{sidecar}");
    assert_idle(&env);
}

/// The phone renames the event in the same edit that drops its recurrence;
/// accepting takes the phone's name, since only the phone changed it.
fn accept_with_phone_rename(applied: Option<&str>) -> clearhead_core::Action {
    let (env, path) = habit_made_one_off_after(applied);
    let event = fs::read_to_string(&path).unwrap();
    fs::write(
        &path,
        event.replace("SUMMARY:Review", "SUMMARY:Weekly review"),
    )
    .unwrap();
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{HABIT}")])
        .assert()
        .success();
    assert!(
        fs::read_to_string(&path)
            .unwrap()
            .contains("SUMMARY:Weekly review"),
        "the event keeps the phone's name"
    );
    assert_idle(&env);
    let one_off = applied.map_or(HABIT.to_owned(), |_| {
        first_occurrence(HABIT, "U:2026-11-11T09:00:00Z").to_string()
    });
    action(&env, &one_off)
}

#[test]
fn accepting_a_habit_made_one_off_takes_a_rename_the_phone_made_with_it() {
    let one_off = accept_with_phone_rename(Some("2026-11-11T12:00:00Z"));
    assert_eq!(one_off.name, "Weekly review");
}

#[test]
fn accepting_a_habit_with_no_open_occurrence_made_one_off_takes_a_phone_rename() {
    let one_off = accept_with_phone_rename(None);
    assert_eq!(one_off.name, "Weekly review");
}

#[test]
fn accepting_a_habit_made_one_off_renamed_on_both_sides_is_a_conflict() {
    let (env, path) = habit_made_one_off_after(None);
    let event = fs::read_to_string(&path).unwrap();
    fs::write(
        &path,
        event.replace("SUMMARY:Review", "SUMMARY:Weekly review"),
    )
    .unwrap();
    let habits = env.data_dir.join("charters/next.habits.actions");
    let text = fs::read_to_string(&habits).unwrap();
    fs::write(&habits, text.replacen("Review", "Monthly review", 1)).unwrap();
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{HABIT}")])
        .assert()
        .code(2)
        .stdout(contains(
            r#"conflict title action="Monthly review" calendar="Weekly review""#,
        ))
        .stdout(contains("kind change accepted, Habit ended"));
    assert!(
        fs::read_to_string(&path)
            .unwrap()
            .contains("SUMMARY:Weekly review")
    );
    assert_eq!(action(&env, HABIT).name, "Monthly review");
}

#[test]
fn reverting_a_habit_made_one_off_restores_its_series_and_changes_nothing_here() {
    let (env, path) = habit_made_one_off();
    let charters = snapshot_tree(&env.data_dir.join("charters"));
    env.command()
        .args(["sync", "calendar", "--revert", &format!("#{HABIT}")])
        .assert()
        .success()
        .stdout(contains(format!(
            "kind change reverted, recurring again: Review #{HABIT}"
        )));
    let event = fs::read_to_string(&path).unwrap();
    assert!(event.contains("RRULE:FREQ=DAILY;COUNT=3"), "{event}");
    assert_eq!(snapshot_tree(&env.data_dir.join("charters")), charters);
    assert_idle(&env);
}

/// The phone moved the Habit's last, not yet generated, occurrence two hours
/// later; a sync keeps the move waiting. Returns the move's override text.
fn move_waiting_slot(env: &TestEnv) -> &'static str {
    const MOVE: &str = "BEGIN:VEVENT\r\nUID:HABIT_ID\r\nDTSTAMP:20261101T000000Z\r\nRECURRENCE-ID:20261111T090000Z\r\nDTSTART:20261111T110000Z\r\nDTEND:20261111T120000Z\r\nSUMMARY:Review\r\nEND:VEVENT\r\n";
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{HABIT}.ics"));
    let series = fs::read_to_string(&path).unwrap();
    let moved = MOVE.replace("HABIT_ID", HABIT);
    fs::write(
        &path,
        series.replacen("END:VCALENDAR", &format!("{moved}END:VCALENDAR"), 1),
    )
    .unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert!(
        sidecar(env)["habits"][HABIT]["pending_overrides"]
            .as_object()
            .is_some_and(|pending| pending.len() == 1),
        "{}",
        sidecar(env)
    );
    "RECURRENCE-ID:20261111T090000Z"
}

/// A Habit with a move waiting for its last slot, whose event then lost its
/// recurrence. Returns the event's path and the move's RECURRENCE-ID line.
fn habit_with_waiting_move_made_one_off() -> (TestEnv, PathBuf, &'static str) {
    let (env, _) = habit_made_one_off_after(Some("2026-11-09T12:00:00Z"));
    // The fixture dropped the recurrence; put it back to record the move first.
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{HABIT}.ics"));
    let single = fs::read_to_string(&path).unwrap();
    fs::write(
        &path,
        single.replacen(
            "\r\nSUMMARY:",
            "\r\nRRULE:FREQ=DAILY;COUNT=3\r\nSUMMARY:",
            1,
        ),
    )
    .unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    let slot = move_waiting_slot(&env);
    drop_recurrence(&env, HABIT);
    (env, path, slot)
}

/// The Habit ended, so no slot is left for the move to wait for.
#[test]
fn accepting_a_habit_made_one_off_drops_its_waiting_move() {
    let (env, _, _) = habit_with_waiting_move_made_one_off();
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{HABIT}")])
        .assert()
        .success();
    let sidecar = sidecar(&env);
    assert!(
        sidecar["habits"][HABIT].get("pending_overrides").is_none(),
        "{sidecar}"
    );
    assert_idle(&env);
}

/// Revert a Habit made one-off whose waiting move the phone kept or
/// dropped: the series comes back with the move on it once.
fn revert_with_waiting_move(phone_drops_the_move: bool) {
    let (env, path, slot) = habit_with_waiting_move_made_one_off();
    if phone_drops_the_move {
        let event = fs::read_to_string(&path).unwrap();
        let start = event
            .find(slot)
            .and_then(|at| event[..at].rfind("BEGIN:VEVENT"))
            .unwrap();
        let end = start + event[start..].find("END:VEVENT\r\n").unwrap() + "END:VEVENT\r\n".len();
        fs::write(&path, format!("{}{}", &event[..start], &event[end..])).unwrap();
    }
    let charters = snapshot_tree(&env.data_dir.join("charters"));
    env.command()
        .args(["sync", "calendar", "--revert", &format!("#{HABIT}")])
        .assert()
        .success();
    let event = fs::read_to_string(&path).unwrap();
    assert!(event.contains("RRULE:FREQ=DAILY;COUNT=3"), "{event}");
    assert_eq!(event.matches(slot).count(), 1, "{event}");
    assert!(event.contains("DTSTART:20261111T110000Z"), "{event}");
    assert_eq!(snapshot_tree(&env.data_dir.join("charters")), charters);
    assert_idle(&env);
}

#[test]
fn reverting_a_habit_made_one_off_keeps_a_waiting_move_the_phone_kept() {
    revert_with_waiting_move(false);
}

#[test]
fn reverting_a_habit_made_one_off_restores_a_waiting_move_the_phone_dropped() {
    revert_with_waiting_move(true);
}

#[test]
fn accept_all_answers_kind_changes_in_both_directions() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.actions",
        &format!("[ ] Dentist @2026-11-10T09:00:00Z/2026-11-10T10:00:00Z #{ACTION}\n"),
    );
    env.write_actions("next.habits.actions", &format!("{REVIEW} #{HABIT}\n"));
    env.command().args(["sync", "calendar"]).assert().success();
    let dentist = env.data_dir.join(format!("plans/{ROOT_ID}/{ACTION}.ics"));
    let one_off = fs::read_to_string(&dentist).unwrap();
    fs::write(
        &dentist,
        one_off.replacen(
            "\r\nSUMMARY:",
            "\r\nRRULE:FREQ=WEEKLY;COUNT=4\r\nSUMMARY:",
            1,
        ),
    )
    .unwrap();
    drop_recurrence(&env, HABIT);

    env.command()
        .args(["sync", "calendar", "--accept-all"])
        .assert()
        .success();
    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert!(
        habits.contains(ACTION) && !habits.contains(HABIT),
        "{habits}"
    );
    let actions = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
    assert!(
        actions.contains(HABIT) && !actions.contains(ACTION),
        "{actions}"
    );
    assert_idle(&env);
}

#[test]
fn a_floating_one_off_made_recurring_becomes_a_floating_habit_on_any_machine() {
    for zone in ["UTC", "PST8PDT,M3.2.0,M11.1.0"] {
        let env = TestEnv::new();
        env.declare_root();
        env.write_actions(
            "next.actions",
            &format!("[ ] Dentist @2030-01-08T09:00/2030-01-08T10:00 #{ACTION}\n"),
        );
        env.command()
            .env("TZ", zone)
            .args(["sync", "calendar"])
            .assert()
            .success();
        make_weekly(&env);
        env.command()
            .env("TZ", zone)
            .args(["sync", "calendar", "--accept", &format!("#{ACTION}")])
            .assert()
            .success();

        let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
        let line = habits.lines().find(|l| l.contains(ACTION)).unwrap();
        assert!(line.contains("@2030-01-08T09:00"), "TZ={zone}: {line}");
        assert!(
            !line.contains('Z'),
            "TZ={zone}: the series stays floating: {line}"
        );
        let first = first_occurrence(ACTION, "F:2030-01-08T09:00:00");
        assert_eq!(occurrence_ids(&env), vec![first], "TZ={zone}");
        let before = snapshot_tree(&env.data_dir);
        env.command()
            .env("TZ", zone)
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stdout(contains("Already in sync."));
        assert_eq!(snapshot_tree(&env.data_dir), before, "TZ={zone}");
    }
}

#[test]
fn reverting_an_unzoned_one_off_made_recurring_writes_it_in_the_host_zone() {
    let la = "America/Los_Angeles";
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.actions",
        &format!("[ ] Dentist @2026-11-10T09:00/2026-11-10T10:00 #{ACTION}\n"),
    );
    env.command()
        .env("TZ", la)
        .args(["sync", "calendar"])
        .assert()
        .success();
    let path = make_weekly(&env);

    env.command()
        .env("TZ", la)
        .args(["sync", "calendar", "--revert", &format!("#{ACTION}")])
        .assert()
        .success();

    let event = fs::read_to_string(&path).unwrap();
    assert!(!event.contains("RRULE:FREQ=WEEKLY"), "{event}");
    assert!(
        event.contains("DTSTART;TZID=America/Los_Angeles:20261110T090000\r\n"),
        "{event}"
    );
    assert!(
        event.contains("BEGIN:VTIMEZONE\r\nTZID:America/Los_Angeles\r\n"),
        "{event}"
    );
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .env("TZ", la)
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}
