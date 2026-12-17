//! A calendar start ClearHead cannot read never reads as "no start" (Core
//! =unreadable-dtstart). RFC 5545 3.3.5 forbids a TZID on a UTC time; when the
//! TZID itself names UTC the two parts agree and the time reads as UTC, and any
//! other TZID on a UTC time contradicts itself, so sync refuses the resource.

use std::path::{Path, PathBuf};

use chrono::{NaiveDate, Utc};
use clearhead_cli::filesystem::calendar::sync_calendar;
use clearhead_core::workspace::parse_actions;

const CHARTER: &str = "01951111-0000-7000-8000-0000000000f1";

struct Published {
    _temp: tempfile::TempDir,
    project: PathBuf,
    actions: PathBuf,
    resource: PathBuf,
}

/// One Action at 2037-01-05 09:00-10:00 UTC, published by a first sync.
fn published() -> Published {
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
    std::fs::write(
        &actions,
        "[ ] buy soap @2037-01-05T09:00:00Z/2037-01-05T10:00:00Z #01951111-0000-7000-8000-0000000000a1\n",
    )
    .unwrap();
    sync_calendar(&project, None).unwrap();
    let collection = project.join(".clearhead/plans").join(CHARTER);
    let resource = std::fs::read_dir(&collection)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .find(|path| path.extension().is_some_and(|ext| ext == "ics"))
        .expect("the first sync publishes the Action");
    Published {
        _temp: temp,
        project,
        actions,
        resource,
    }
}

/// Rewrite the resource's start and end (DTEND, or the DURATION a VTODO is
/// published with) as a calendar app would.
fn rewrite_bounds(resource: &Path, start: &str, end: &str) {
    let source = std::fs::read_to_string(resource).unwrap();
    let rewritten = source
        .split_inclusive("\r\n")
        .map(|line| {
            if line.starts_with("DTSTART") {
                format!("{start}\r\n")
            } else if line.starts_with("DTEND") || line.starts_with("DURATION") {
                format!("{end}\r\n")
            } else {
                line.to_string()
            }
        })
        .collect::<String>();
    assert!(rewritten.contains(end), "the resource carries an end");
    std::fs::write(resource, rewritten).unwrap();
}

fn start_of(actions: &Path) -> chrono::DateTime<Utc> {
    let parsed = parse_actions(&std::fs::read_to_string(actions).unwrap()).unwrap();
    let start = parsed[0]
        .planned
        .as_ref()
        .expect("the Action keeps a schedule")
        .start;
    let offset = start.offset.expect("a UTC schedule keeps its offset");
    (start.local - offset).and_utc()
}

fn utc(day: u32, hour: u32) -> chrono::DateTime<Utc> {
    NaiveDate::from_ymd_opt(2037, 1, day)
        .unwrap()
        .and_hms_opt(hour, 0, 0)
        .unwrap()
        .and_utc()
}

#[test]
fn a_utc_time_also_labelled_tzid_utc_moves_the_action() {
    let ws = published();
    rewrite_bounds(
        &ws.resource,
        "DTSTART;TZID=UTC:20370106T110000Z",
        "DTEND;TZID=UTC:20370106T120000Z",
    );

    sync_calendar(&ws.project, None).unwrap();

    assert_eq!(start_of(&ws.actions), utc(6, 11));
}

#[test]
fn a_utc_time_with_a_non_utc_tzid_refuses_sync_and_keeps_the_schedule() {
    let ws = published();
    let before = std::fs::read(&ws.actions).unwrap();
    rewrite_bounds(
        &ws.resource,
        "DTSTART;TZID=America/New_York:20370106T110000Z",
        "DTEND;TZID=America/New_York:20370106T120000Z",
    );

    let error = sync_calendar(&ws.project, None).unwrap_err().to_string();

    assert!(error.contains("DTSTART"), "{error}");
    assert!(error.contains("America/New_York"), "{error}");
    assert_eq!(std::fs::read(&ws.actions).unwrap(), before);
    assert_eq!(start_of(&ws.actions), utc(5, 9));
}

#[test]
fn an_unreadable_start_refuses_sync_and_keeps_the_schedule() {
    let ws = published();
    let before = std::fs::read(&ws.actions).unwrap();
    rewrite_bounds(
        &ws.resource,
        "DTSTART:tomorrow-ish",
        "DTEND:20370106T120000Z",
    );

    let error = sync_calendar(&ws.project, None).unwrap_err().to_string();

    assert!(error.contains("DTSTART"), "{error}");
    assert_eq!(std::fs::read(&ws.actions).unwrap(), before);
}

#[test]
fn an_unreadable_end_refuses_sync_and_keeps_the_schedule() {
    let ws = published();
    let before = std::fs::read(&ws.actions).unwrap();
    rewrite_bounds(
        &ws.resource,
        "DTSTART:20370106T110000Z",
        "DTEND;TZID=America/New_York:20370106T120000Z",
    );

    let error = sync_calendar(&ws.project, None).unwrap_err().to_string();

    assert!(error.contains("DTEND"), "{error}");
    assert_eq!(std::fs::read(&ws.actions).unwrap(), before);
}
