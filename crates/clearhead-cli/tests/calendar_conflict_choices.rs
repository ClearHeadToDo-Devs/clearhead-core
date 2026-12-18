//! One sync can settle several conflicts, each its own way: the terminal
//! prompt answers conflict by conflict (=conflict-choices), as --conflict
//! with --action does for one.

use std::path::{Path, PathBuf};

use clearhead_cli::filesystem::calendar::{
    CalendarSyncOptions, sync_calendar, sync_calendar_with_options,
};
use clearhead_core::config::PlanComponentKind;
use clearhead_core::{SyncConflictChoice, SyncConflictResolution};

const CHARTER: &str = "01951111-0000-7000-8000-0000000000f1";
const SOAP: &str = "01951111-0000-7000-8000-0000000000a1";
const MILK: &str = "01951111-0000-7000-8000-0000000000a2";

struct Workspace {
    _temp: tempfile::TempDir,
    project: PathBuf,
    actions: PathBuf,
}

fn line(name: &str, id: &str) -> String {
    format!("[ ] {name} @2037-01-05T09:00:00Z/2037-01-05T10:00:00Z #{id}\n")
}

/// Soap and milk, published, then renamed both here and on the calendar.
fn two_conflicts() -> Workspace {
    let temp = tempfile::tempdir().unwrap();
    let project = temp.path().join("project");
    let charters = project.join(".clearhead/charters");
    std::fs::create_dir_all(&charters).unwrap();
    std::fs::write(
        charters.join("home.md"),
        format!("---\nid: {CHARTER}\n---\n# Home\n"),
    )
    .unwrap();
    let actions = charters.join("home.actions");
    std::fs::write(&actions, line("soap", SOAP) + &line("milk", MILK)).unwrap();
    sync_calendar(&project, None).unwrap();

    std::fs::write(&actions, line("soap here", SOAP) + &line("milk here", MILK)).unwrap();
    let collection = project.join(".clearhead/plans").join(CHARTER);
    for (id, name) in [(SOAP, "soap"), (MILK, "milk")] {
        let path = collection.join(format!("{id}.ics"));
        let source = std::fs::read_to_string(&path).unwrap();
        let renamed = source.replace(
            &format!("SUMMARY:{name}\r\n"),
            &format!("SUMMARY:{name} on the phone\r\n"),
        );
        assert_ne!(renamed, source);
        std::fs::write(&path, renamed).unwrap();
    }
    Workspace {
        _temp: temp,
        project,
        actions,
    }
}

fn choice(prefer: SyncConflictResolution, id: &str) -> SyncConflictChoice {
    SyncConflictChoice {
        prefer,
        action: Some(format!("#{id}")),
    }
}

fn sync_with(project: &Path, conflicts: Vec<SyncConflictChoice>) -> usize {
    let options = CalendarSyncOptions {
        conflicts,
        ..CalendarSyncOptions::default()
    };
    sync_calendar_with_options(project, None, PlanComponentKind::VTodo, options)
        .unwrap()
        .applied
        .conflict
}

#[test]
fn each_conflict_takes_the_side_chosen_for_it() {
    let ws = two_conflicts();

    let left = sync_with(
        &ws.project,
        vec![
            choice(SyncConflictResolution::PreferAction, SOAP),
            choice(SyncConflictResolution::PreferCalendar, MILK),
        ],
    );

    assert_eq!(left, 0);
    let text = std::fs::read_to_string(&ws.actions).unwrap();
    assert!(text.contains("soap here"), "{text}");
    assert!(text.contains("milk on the phone"), "{text}");
    assert_eq!(sync_with(&ws.project, Vec::new()), 0);
    assert!(sync_calendar(&ws.project, None).unwrap().report.is_empty());
}

#[test]
fn a_conflict_without_a_choice_stays_a_conflict() {
    let ws = two_conflicts();

    let left = sync_with(
        &ws.project,
        vec![choice(SyncConflictResolution::PreferCalendar, MILK)],
    );

    assert_eq!(left, 1);
    let text = std::fs::read_to_string(&ws.actions).unwrap();
    assert!(text.contains("soap here"), "{text}");
    assert!(text.contains("milk on the phone"), "{text}");
}
