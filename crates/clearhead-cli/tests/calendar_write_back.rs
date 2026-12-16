//! A calendar sync that writes an .actions file back writes only what it
//! changed: other lines keep their bytes, and no line gains the charter hint
//! the loader gives every Action that names none (`*<charter>`).

mod common;

use std::fs;
use std::path::PathBuf;

use common::{ROOT_ID, TestEnv};

const DENTIST: &str = "01951111-0000-7000-8000-0000000000b1";
const GROCERIES: &str = "01951111-0000-7000-8000-0000000000b2";
const CALL: &str = "01951111-0000-7000-8000-0000000000b3";

/// A synced Dentist one-off beside an unscheduled line and a line that
/// names its charter itself; returns the actions file, its lines, and the
/// Dentist event.
fn synced() -> (TestEnv, PathBuf, [String; 3], PathBuf) {
    let env = TestEnv::new();
    env.declare_root();
    let lines = [
        format!("[ ] Dentist @2026-12-20T09:00/2026-12-20T10:00 #{DENTIST}"),
        format!("[ ] Groceries !3 +errands #{GROCERIES}"),
        format!("[ ] Call the bank *next #{CALL}"),
    ];
    env.write_actions("next.actions", &format!("{}\n", lines.join("\n")));
    env.command().args(["sync", "calendar"]).assert().success();
    let actions = env.data_dir.join("charters/next.actions");
    assert_eq!(
        fs::read_to_string(&actions).unwrap(),
        format!("{}\n", lines.join("\n"))
    );
    let event = env.data_dir.join(format!("plans/{ROOT_ID}/{DENTIST}.ics"));
    (env, actions, lines, event)
}

fn edit_event(event: &PathBuf, from: &str, to: &str) {
    let source = fs::read_to_string(event).unwrap();
    assert!(source.contains(from), "{source}");
    fs::write(event, source.replacen(from, to, 1)).unwrap();
}

#[test]
fn a_pulled_rename_changes_only_the_renamed_line() {
    let (env, actions, [dentist, groceries, call], event) = synced();
    edit_event(&event, "SUMMARY:Dentist", "SUMMARY:Dentist checkup");
    env.command().args(["sync", "calendar"]).assert().success();

    let renamed = dentist.replace("Dentist", "Dentist checkup");
    assert_eq!(
        fs::read_to_string(&actions).unwrap(),
        format!("{renamed}\n{groceries}\n{call}\n")
    );
}

#[test]
fn accepting_a_kind_change_leaves_the_other_lines_as_they_were() {
    let (env, actions, [_, groceries, call], event) = synced();
    edit_event(
        &event,
        "\r\nSUMMARY:",
        "\r\nRRULE:FREQ=WEEKLY;COUNT=2\r\nSUMMARY:",
    );
    env.command()
        .args(["sync", "calendar", "--accept", &format!("#{DENTIST}")])
        .assert()
        .success();

    // The Habit's first occurrence takes the Dentist line's place.
    let text = fs::read_to_string(&actions).unwrap();
    let (first, rest) = text.split_once('\n').unwrap();
    assert!(
        first.starts_with("[ ] Dentist @") && !first.contains(DENTIST) && !first.contains('*'),
        "{text}"
    );
    assert_eq!(rest, format!("{groceries}\n{call}\n"));
    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert!(!habits.contains('*'), "{habits}");
}
