//! W019: an open Habit whose rule has run out (linting.md).

use chrono::{DateTime, FixedOffset};
use clearhead_core::parse_document;
use clearhead_core::workspace::habit_files::lint_action_file;
use clearhead_core::workspace::{
    MountInventory, MountReadEvidence, ResourceRevision, ResourceSnapshot, WorkspaceAssemblyInput,
    WorkspaceInventory, WorkspaceMounts, WorkspacePath, WorkspaceSnapshot, assemble_workspace,
};
use std::path::Path;

const HABIT: &str = "019c4f48-6441-75dd-b285-33718b9be996";

fn at(text: &str) -> DateTime<FixedOffset> {
    text.parse().unwrap()
}

fn w019(line: &str) -> usize {
    let doc = parse_document(&format!("{line} #{HABIT}\n")).unwrap();
    lint_action_file(
        &doc,
        Path::new("review.habits.actions"),
        &at("2026-12-15T12:00:00Z"),
    )
    .iter()
    .filter(|d| d.code == "W019")
    .count()
}

#[test]
fn an_open_habit_past_its_until_is_w019() {
    assert_eq!(
        w019("[ ] Water @2026-06-01 R:FREQ=WEEKLY;UNTIL=20260901"),
        1
    );
}

#[test]
fn an_open_habit_whose_count_is_spent_is_w019() {
    assert_eq!(w019("[-] Water @2026-12-01 R:FREQ=DAILY;COUNT=3"), 1);
}

#[test]
fn a_habit_with_a_slot_still_to_come_is_not_w019() {
    assert_eq!(w019("[ ] Water @2026-12-01 R:FREQ=DAILY;COUNT=30"), 0);
    assert_eq!(
        w019("[ ] Water @2026-06-01 R:FREQ=WEEKLY;UNTIL=20270101"),
        0
    );
}

#[test]
fn an_endless_rule_is_not_w019() {
    assert_eq!(w019("[ ] Water @2026-06-01 R:FREQ=WEEKLY"), 0);
}

#[test]
fn a_closed_habit_is_not_w019() {
    assert_eq!(
        w019("[x] Water @2026-06-01 R:FREQ=WEEKLY;UNTIL=20260901 %2026-09-02T10:00"),
        0
    );
}

fn doctor_codes(now: &str) -> Vec<String> {
    let path = WorkspacePath::new("charters/review.habits.actions").unwrap();
    let revision = ResourceRevision::new("habit-revision");
    let snapshot = ResourceSnapshot::new(
        path.clone(),
        format!("[ ] Water @2026-06-01 R:FREQ=WEEKLY;UNTIL=20260901 #{HABIT}\n").into_bytes(),
        revision.clone(),
    );
    let input = WorkspaceAssemblyInput {
        root_charter: "workspace".into(),
        inventory: WorkspaceMounts {
            workspace: MountInventory {
                files: WorkspaceInventory::new([(path, revision)]),
                collections: Default::default(),
            },
            external_plans: None,
        },
        reads: WorkspaceMounts {
            workspace: MountReadEvidence {
                snapshot: WorkspaceSnapshot::new([snapshot]).unwrap(),
                failures: vec![],
            },
            external_plans: None,
        },
        charter_ids: Default::default(),
        now: at(now),
    };
    assemble_workspace(&input)
        .unwrap()
        .findings
        .iter()
        .map(|finding| finding.code.clone())
        .collect()
}

#[test]
fn doctor_reports_w019_as_of_the_time_its_host_supplies() {
    assert!(
        doctor_codes("2026-12-15T12:00:00Z")
            .iter()
            .any(|c| c == "W019")
    );
    assert!(
        doctor_codes("2026-08-01T12:00:00Z")
            .iter()
            .all(|c| c != "W019")
    );
}
