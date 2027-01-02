//! A time Core cannot read is never lost when a file is rewritten: a command
//! that would rewrite the file refuses, leaves it unchanged, and names the
//! line and the time.
mod common;

use common::TestEnv;
use predicates::str::contains;
use std::fs;

const DONE: &str = "01951111-0000-7000-8000-000000000001";
const HELD: &str = "01951111-0000-7000-8000-000000000002";

fn assert_refused(time_field: &str, unreadable: &str) {
    let env = TestEnv::new();
    let source = format!("[ ] Finish #{DONE}\n[ ] Keep {time_field} #{HELD}\n");
    env.write_actions("work.actions", &source);
    let path = env.data_dir.join("charters/work.actions");

    env.command()
        .args(["complete", "action", &format!("#{DONE}"), "--file"])
        .arg(&path)
        .assert()
        .failure()
        .stderr(contains(unreadable))
        .stderr(contains("line 2"));

    assert_eq!(fs::read_to_string(&path).unwrap(), source, "{time_field}");
}

#[test]
fn an_unknown_zone_is_never_lost() {
    assert_refused(
        "@2027-03-10T09:00[Mars/Olympus]",
        "2027-03-10T09:00[Mars/Olympus]",
    );
}

#[test]
fn an_impossible_date_in_a_planned_time_is_never_lost() {
    assert_refused("@2027-13-45T09:00", "2027-13-45T09:00");
}

#[test]
fn an_unreadable_due_time_is_never_lost() {
    assert_refused(":2027-13-45T09:00", "2027-13-45T09:00");
}

#[test]
fn an_unreadable_completed_time_is_never_lost() {
    assert_refused("%2027-13-45T09:00", "2027-13-45T09:00");
}

#[test]
fn an_unreadable_created_time_is_never_lost() {
    assert_refused("^2027-13-45T09:00", "2027-13-45T09:00");
}

#[test]
fn one_unreadable_end_of_a_range_is_never_lost() {
    assert_refused("@2027-03-10T09:00/2027-13-45T10:00", "2027-13-45T10:00");
    assert_refused("@2027-13-45T09:00/2027-03-10T10:00", "2027-13-45T09:00");
    assert_refused(":2027-03-10T09:00/2027-13-45T10:00", "2027-13-45T10:00");
}
