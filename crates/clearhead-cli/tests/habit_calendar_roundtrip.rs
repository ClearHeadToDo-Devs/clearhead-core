mod common;

const SERIES: &str = "01951111-0000-7000-8000-000000000091";

fn series_fixture(block: &str, description: &str) -> (TestEnv, std::path::PathBuf, String) {
    let env = TestEnv::new();
    env.declare_root();
    let text = format!(
        "[=] Review {description} @{block} R:FREQ=DAILY;COUNT=3 :2026-12-01 !2 +work #{SERIES}\n  >[ ]  Keep step #01951111-0000-7000-8000-000000000092\n"
    );
    env.write_actions("next.habits.actions", &text);
    env.command().args(["sync", "calendar"]).assert().success();
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics"));
    (env, path, text)
}

/// Each component's lines in any order: a calendar write keeps meaning, not
/// property order (clearhead-core Decision 9).
fn meaning(ics: &str) -> Vec<Vec<&str>> {
    let (mut open, mut closed): (Vec<Vec<&str>>, _) = (Vec::new(), Vec::new());
    for line in ics.lines() {
        if line.starts_with("BEGIN:") {
            open.push(vec![line]);
        } else if line.starts_with("END:") {
            let mut component = open.pop().expect("END without BEGIN");
            component.sort_unstable();
            closed.push(component);
        } else {
            open.last_mut()
                .expect("line outside a component")
                .push(line);
        }
    }
    closed
}

fn assert_series_stable(env: &TestEnv) {
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn calendar_description_changes_the_whole_description_and_template_binding() {
    let (env, path, original) = series_fixture("2026-11-09", "$template: old\n\nOld body$");
    let peer = fs::read_to_string(&path).unwrap().replace(
        "template: old\\n\\nOld body",
        "template: phone\\n\\nBudget $5 and [notes]",
    );
    fs::write(&path, &peer).unwrap();
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success()
        .stdout(contains("pull calendar → habit description"));
    assert_eq!(snapshot_tree(&env.data_dir), before);
    env.command().args(["sync", "calendar"]).assert().success();
    let text_path = env.data_dir.join("charters/next.habits.actions");
    assert_eq!(
        fs::read_to_string(&text_path).unwrap(),
        original.replace(
            "template: old\n\nOld body",
            "template: phone\n\nBudget \\$5 and \\[notes]"
        )
    );
    assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    assert_series_stable(&env);

    // Removing DESCRIPTION clears both the body and the binding.
    fs::write(
        &path,
        peer.lines()
            .filter(|line| !line.starts_with("DESCRIPTION:"))
            .collect::<Vec<_>>()
            .join("\r\n")
            + "\r\n",
    )
    .unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert!(
        !fs::read_to_string(&text_path)
            .unwrap()
            .contains("template:")
    );
    assert_series_stable(&env);

    // A local description added after that deletion is published again.
    let local = fs::read_to_string(&text_path)
        .unwrap()
        .replace("Review", "Review $template: local\n\nNew body$");
    fs::write(&text_path, local).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert!(
        fs::read_to_string(&path)
            .unwrap()
            .contains("DESCRIPTION:template: local\\n\\nNew body")
    );
    assert_series_stable(&env);
}

#[test]
fn calendar_block_edits_keep_date_floating_utc_offset_and_iana_frames() {
    for (native, start, end, replacement) in [
        (
            "2026-11-09/2026-11-10",
            "DTSTART;VALUE=DATE:20261109",
            "DTEND;VALUE=DATE:20261111",
            "2026-11-12/2026-11-13",
        ),
        (
            "2026-11-09T09:00/2026-11-09T10:00",
            "DTSTART:20261109T090000",
            "DTEND:20261109T100000",
            "2026-11-12T09:00/2026-11-12T10:00",
        ),
        (
            "2026-11-09T09:00Z/2026-11-09T10:00Z",
            "DTSTART:20261109T090000Z",
            "DTEND:20261109T100000Z",
            "2026-11-12T09:00Z/2026-11-12T10:00Z",
        ),
        (
            "2026-11-09T09:00+05:30/2026-11-09T10:00+05:30",
            "DTSTART;TZID=ClearHead-UTC+0530:20261109T090000",
            "DTEND;TZID=ClearHead-UTC+0530:20261109T100000",
            "2026-11-12T09:00+05:30/2026-11-12T10:00+05:30",
        ),
    ] {
        let (env, path, original) = series_fixture(native, "$Keep body$");
        let peer = fs::read_to_string(&path)
            .unwrap()
            .replace(start, &start.replace("20261109", "20261112"))
            .replace(
                end,
                &end.replace("20261111", "20261114")
                    .replace("20261109", "20261112"),
            );
        fs::write(&path, &peer).unwrap();
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stdout(contains("pull calendar → habit block"));
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
            original.replace(native, replacement)
        );
        assert_eq!(fs::read_to_string(&path).unwrap(), peer);
        assert_series_stable(&env);
    }

    let (env, path, original) = series_fixture("2026-11-09T09:00", "");
    let peer = fs::read_to_string(&path).unwrap().replace("DTSTART:20261109T090000", "DTSTART;TZID=America/Los_Angeles:20261112T090000\r\nDTEND;TZID=America/Los_Angeles:20261112T100000");
    fs::write(&path, &peer).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    let text_path = env.data_dir.join("charters/next.habits.actions");
    assert_eq!(
        fs::read_to_string(&text_path).unwrap(),
        original.replace(
            "2026-11-09T09:00",
            "2026-11-12T09:00-08:00/2026-11-12T10:00-08:00"
        )
    );
    let facts: serde_json::Value = serde_json::from_str(
        &fs::read_to_string(env.data_dir.join("charters/.next.json")).unwrap(),
    )
    .unwrap();
    assert_eq!(facts["habits"][SERIES]["frame"], "America/Los_Angeles");
    assert_series_stable(&env);
    // A subsequent local move keeps the series zone, not a host-local/UTC conversion.
    fs::write(
        &text_path,
        fs::read_to_string(&text_path)
            .unwrap()
            .replace("2026-11-12", "2026-11-13"),
    )
    .unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert!(
        fs::read_to_string(&path)
            .unwrap()
            .contains("DTSTART;TZID=America/Los_Angeles:20261113T090000")
    );
    assert_series_stable(&env);
}

fn calendar_exception_edit(key: &str) {
    let (env, path, original) = series_fixture("2026-11-09", "$Keep body$");
    let sidecar = env.data_dir.join("charters/.next.json");
    fs::write(&sidecar, format!(r#"{{"peer":"keep","habits":{{"{SERIES}":{{"pending_overrides":{{"future":"keep"}},"unknown":42}}}}}}"#)).unwrap();
    let peer = fs::read_to_string(&path).unwrap().replace(
        "END:VEVENT",
        &format!("{key};VALUE=DATE:20261110\r\n{key};VALUE=DATE:20261112,20261114\r\nEND:VEVENT"),
    );
    fs::write(&path, &peer).unwrap();
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success()
        .stdout(contains("pull calendar → habit exceptions"));
    assert_eq!(snapshot_tree(&env.data_dir), before);
    env.command().args(["sync", "calendar"]).assert().success();
    let mut facts: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&sidecar).unwrap()).unwrap();
    let field = key.to_ascii_lowercase();
    assert_eq!(
        facts["habits"][SERIES][&field],
        serde_json::json!([
            format!("{key};VALUE=DATE:20261110"),
            format!("{key};VALUE=DATE:20261112,20261114")
        ])
    );
    assert_eq!(facts["peer"], "keep");
    assert_eq!(facts["habits"][SERIES]["unknown"], 42);
    assert_eq!(
        facts["habits"][SERIES]["pending_overrides"]["future"],
        "keep"
    );
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        original
    );
    assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    assert_series_stable(&env);
    // Repeated properties and comma lists describe the same set.
    let equivalent = peer.replace(
        &format!("{key};VALUE=DATE:20261110\r\n{key};VALUE=DATE:20261112,20261114"),
        &format!("{key};VALUE=DATE:20261114,20261110,20261112"),
    );
    fs::write(&path, &equivalent).unwrap();
    assert_series_stable(&env);
    facts["habits"][SERIES][&field] = serde_json::json!([]);
    fs::write(&sidecar, serde_json::to_string_pretty(&facts).unwrap()).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert!(
        !fs::read_to_string(&path)
            .unwrap()
            .contains(&format!("{key};"))
    );
    assert_series_stable(&env);
}

#[test]
fn calendar_exdates_land_on_the_native_habit() {
    calendar_exception_edit("EXDATE");
}

#[test]
fn calendar_rdates_land_on_the_native_habit() {
    calendar_exception_edit("RDATE");
}

#[test]
fn a_habit_conflict_is_settled_for_one_habit_by_its_alias() {
    let (env, path, original) = series_fixture("2026-11-09T09:00", "=review $Base$");
    env.write_actions(
        "next.habits.actions",
        &original.replace("$Base$", "$Local$"),
    );
    let peer = fs::read_to_string(&path)
        .unwrap()
        .replace("DESCRIPTION:Base", "DESCRIPTION:Phone");
    fs::write(&path, &peer).unwrap();
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .code(2)
        .stdout(contains("conflict description"));
    env.command()
        .args([
            "sync",
            "calendar",
            "--conflict",
            "action",
            "--action",
            "review",
        ])
        .assert()
        .success();
    assert!(
        fs::read_to_string(&path)
            .unwrap()
            .contains("DESCRIPTION:Local")
    );
    assert_series_stable(&env);
}

#[test]
fn a_description_conflict_does_not_block_safe_block_and_exception_edits() {
    let (env, path, original) = series_fixture("2026-11-09T09:00", "$Base$");
    env.write_actions(
        "next.habits.actions",
        &original.replace("$Base$", "$Local$"),
    );
    let peer = fs::read_to_string(&path)
        .unwrap()
        .replace("DESCRIPTION:Base", "DESCRIPTION:Phone")
        .replace(
            "DTSTART:20261109T090000",
            "DTSTART:20261110T110000\r\nEXDATE:20261111T110000\r\nRDATE:20261112T110000",
        );
    fs::write(&path, &peer).unwrap();
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .code(2)
        .stdout(contains("conflict description"))
        .stdout(contains("pull calendar → habit block"))
        .stdout(contains("pull calendar → habit exceptions"));
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        original
            .replace("$Base$", "$Local$")
            .replace("2026-11-09T09:00", "2026-11-10T11:00")
    );
    assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    env.command()
        .args([
            "sync",
            "calendar",
            "--conflict",
            "action",
            "--action",
            &format!("#{SERIES}"),
        ])
        .assert()
        .success();
    assert!(
        fs::read_to_string(&path)
            .unwrap()
            .contains("DESCRIPTION:Local")
    );
    assert_series_stable(&env);
}

use std::fs;

use common::{ROOT_ID, TestEnv, snapshot_tree};
use predicates::str::contains;

#[test]
fn description_addition_and_block_end_removal_converge_without_reformatting_other_fields() {
    let (env, path, original) = series_fixture("2026-11-09T09:00/2026-11-09T10:00", "");
    let peer = fs::read_to_string(&path)
        .unwrap()
        .replace(
            "SUMMARY:Review",
            "SUMMARY:Review\r\nDESCRIPTION:template: phone\\nBody",
        )
        .replace("DTEND:20261109T100000\r\n", "");
    fs::write(&path, &peer).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    let native = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert!(native.contains("$template: phone\nBody$"), "{native}");
    assert!(native.contains("@2026-11-09T09:00 R:"), "{native}");
    assert!(native.ends_with(original.split_once(" :").unwrap().1));
    assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    assert_series_stable(&env);
}

#[test]
fn a_local_block_move_adds_its_fixed_zone_without_changing_peer_components() {
    let (env, path, original) = series_fixture("2026-11-09T09:00", "");
    let peer = fs::read_to_string(&path).unwrap().replace("END:VEVENT", "X-PEER:keep\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nDESCRIPTION:Keep\r\nTRIGGER:-PT10M\r\nEND:VALARM\r\nEND:VEVENT");
    fs::write(&path, &peer).unwrap();
    env.write_actions(
        "next.habits.actions",
        &original.replace(
            "2026-11-09T09:00",
            "2026-11-10T09:00+05:30/2026-11-10T10:00+05:30",
        ),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let written = fs::read_to_string(&path).unwrap();
    assert!(written.contains("DTSTART;TZID=ClearHead-UTC+0530:20261110T090000"));
    assert!(written.contains("DTEND;TZID=ClearHead-UTC+0530:20261110T100000"));
    assert!(written.contains("TZID:ClearHead-UTC+0530"));
    assert!(written.contains("X-PEER:keep\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nDESCRIPTION:Keep\r\nTRIGGER:-PT10M\r\nEND:VALARM"));
    assert_series_stable(&env);
}

#[test]
fn block_and_exception_conflicts_leave_a_safe_description_pull_applied() {
    for field in ["block", "exceptions"] {
        let (env, path, original) = series_fixture("2026-11-09", "$Base$");
        let mut peer = fs::read_to_string(&path)
            .unwrap()
            .replace("DESCRIPTION:Base", "DESCRIPTION:Safe phone body");
        if field == "block" {
            env.write_actions(
                "next.habits.actions",
                &original.replace("2026-11-09", "2026-11-10"),
            );
            peer = peer.replace("DTSTART;VALUE=DATE:20261109", "DTSTART;VALUE=DATE:20261111");
        } else {
            env.write_text(
                "charters/.next.json",
                &format!(
                    r#"{{"habits":{{"{SERIES}":{{"exdate":["EXDATE;VALUE=DATE:20261110"]}}}}}}"#
                ),
            );
            peer = peer.replace("END:VEVENT", "EXDATE;VALUE=DATE:20261111\r\nEND:VEVENT");
        }
        fs::write(&path, &peer).unwrap();
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .code(2)
            .stdout(contains(format!("conflict {field}")));
        assert!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions"))
                .unwrap()
                .contains("$Safe phone body$")
        );
        assert_eq!(fs::read_to_string(&path).unwrap(), peer);
        env.command()
            .args([
                "sync",
                "calendar",
                "--conflict",
                "calendar",
                "--action",
                &format!("#{SERIES}"),
            ])
            .assert()
            .success();
        if field == "block" {
            assert!(
                fs::read_to_string(env.data_dir.join("charters/next.habits.actions"))
                    .unwrap()
                    .contains("@2026-11-11")
            );
        } else {
            let facts: serde_json::Value = serde_json::from_str(
                &fs::read_to_string(env.data_dir.join("charters/.next.json")).unwrap(),
            )
            .unwrap();
            assert_eq!(
                facts["habits"][SERIES]["exdate"],
                serde_json::json!(["EXDATE;VALUE=DATE:20261111"])
            );
        }
        assert_series_stable(&env);
    }
}

#[test]
fn sync_exports_one_recurring_event_from_a_native_habit() {
    const HABIT: &str = "01951111-0000-7000-8000-000000000011";
    const STEP: &str = "01951111-0000-7000-8000-000000000012";
    const REVIEW: &str = "01951111-0000-7000-8000-0000000000e1";
    let env = TestEnv::new();
    let definition = format!(
        "[=] Review $Weekly checklist$ @2026-11-05/2026-11-06 R:FREQ=WEEKLY;COUNT=2 :2026-11-09 !2 +work #{HABIT}\n  >[ ] Template step #{STEP}\n"
    );
    env.write_actions("review.habits.actions", &definition);
    let actions = "[ ] Unscheduled #01951111-0000-7000-8000-000000000013\n";
    env.write_actions("review.actions", actions);
    env.write_text(
        "charters/review.md",
        &format!("---\nid: {REVIEW}\n---\n# Review\n"),
    );
    env.write_text(
        "charters/.review.json",
        &format!(r#"{{"habits":{{"{HABIT}":{{"exdate":["EXDATE;VALUE=DATE:20261112"]}}}}}}"#),
    );

    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success()
        .stdout(contains("1 push, 0 pull"));
    assert_eq!(snapshot_tree(&env.data_dir), before);

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("1 push, 0 pull"));
    let path = env.data_dir.join(format!("plans/{REVIEW}/{HABIT}.ics"));
    let event = fs::read_to_string(&path).unwrap();
    assert_eq!(event.matches("BEGIN:VEVENT").count(), 1, "{event}");
    for line in [
        format!("UID:{HABIT}"),
        "SUMMARY:Review".into(),
        "DESCRIPTION:Weekly checklist".into(),
        "DTSTART;VALUE=DATE:20261105".into(),
        "DTEND;VALUE=DATE:20261107".into(),
        "RRULE:FREQ=WEEKLY;COUNT=2".into(),
        "EXDATE;VALUE=DATE:20261112".into(),
    ] {
        assert!(event.lines().any(|actual| actual == line), "{event}");
    }
    for local in [
        "BEGIN:VTODO",
        "Template step",
        "20261109",
        "PRIORITY",
        "CATEGORIES",
        "STATUS",
    ] {
        assert!(!event.contains(local), "{event}");
    }

    // The next sync sees the projection; it must not adopt it as a legacy
    // calendar-owned recurring Plan and stamp another occurrence into text.
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(fs::read_to_string(path).unwrap(), event);
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/review.habits.actions")).unwrap(),
        definition
    );
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/review.actions")).unwrap(),
        actions
    );
}

#[test]
fn series_merges_a_local_rename_and_calendar_rule_edit_independently() {
    const HABIT: &str = "01951111-0000-7000-8000-000000000051";
    const STEP: &str = "01951111-0000-7000-8000-000000000052";
    let env = TestEnv::new();
    env.declare_root();
    let original = format!(
        "[=] Review $Keep this$ @2026-11-09T09:00 R:FREQ=DAILY;COUNT=2 :2026-11-09T11:00 !2 +work #{HABIT}\n  >[ ]  Template step #{STEP}\n"
    );
    env.write_actions("next.habits.actions", &original);
    let sync = || {
        let mut command = env.command();
        command.args(["sync", "calendar"]);
        command
    };
    sync().assert().success();

    let local = original.replace("Review", "Weekly review");
    env.write_actions("next.habits.actions", &local);
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{HABIT}.ics"));
    let peer = fs::read_to_string(&path)
        .unwrap()
        .replace("FREQ=DAILY;COUNT=2", "FREQ=WEEKLY;COUNT=4")
        .replace("END:VEVENT", "X-PEER:keep-this\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nDESCRIPTION:Reminder\r\nTRIGGER:-PT10M\r\nEND:VALARM\r\nEND:VEVENT")
        .replacen("BEGIN:VEVENT", &format!("BEGIN:VEVENT\r\nUID:{HABIT}\r\nRECURRENCE-ID:20261116T090000\r\nDTSTART:20261116T110000\r\nSUMMARY:Moved slot\r\nEND:VEVENT\r\nBEGIN:VEVENT"), 1);
    fs::write(&path, &peer).unwrap();
    let before = snapshot_tree(&env.data_dir);
    sync()
        .arg("--dry-run")
        .assert()
        .success()
        .stdout(contains("push habit → calendar title"))
        .stdout(contains("pull calendar → habit recurrence"))
        .stdout(contains("1 push, 1 pull"));
    assert_eq!(snapshot_tree(&env.data_dir), before);
    sync().assert().success().stdout(contains("1 push, 1 pull"));
    let text_path = env.data_dir.join("charters/next.habits.actions");
    assert_eq!(
        fs::read_to_string(&text_path).unwrap(),
        local.replace("FREQ=DAILY;COUNT=2", "FREQ=WEEKLY;COUNT=4")
    );
    assert_eq!(
        meaning(&fs::read_to_string(&path).unwrap()),
        meaning(&peer.replace("SUMMARY:Review", "SUMMARY:Weekly review"))
    );
    assert!(!env.data_dir.join("charters/next.actions").exists());
    sync()
        .assert()
        .success()
        .stdout(contains("Already in sync."));

    // Reordering rule parts is not a recurrence edit.
    let reordered = fs::read_to_string(&path)
        .unwrap()
        .replace("FREQ=WEEKLY;COUNT=4", "COUNT=4;FREQ=WEEKLY");
    fs::write(&path, &reordered).unwrap();
    sync()
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(fs::read_to_string(&path).unwrap(), reordered);

    // A conflicting title does not block a safe rule change. The existing
    // scoped conflict command can then choose the calendar's title.
    fs::write(
        &text_path,
        fs::read_to_string(&text_path)
            .unwrap()
            .replace("Weekly review", "Local review"),
    )
    .unwrap();
    let peer = reordered
        .replace("SUMMARY:Weekly review", r"SUMMARY:Peer\, review")
        .replace("COUNT=4;FREQ=WEEKLY", "COUNT=5;FREQ=WEEKLY");
    fs::write(&path, &peer).unwrap();
    sync().assert().code(2).stdout(contains("conflict title"));
    assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    let while_conflicted = fs::read_to_string(&text_path).unwrap();
    assert!(while_conflicted.contains("Local review"));
    assert!(while_conflicted.contains("R:COUNT=5;FREQ=WEEKLY"));
    sync()
        .args(["--conflict", "calendar", "--action", &format!("#{HABIT}")])
        .assert()
        .success();
    assert!(
        fs::read_to_string(text_path)
            .unwrap()
            .contains("Peer, review")
    );
    sync()
        .assert()
        .success()
        .stdout(contains("Already in sync."));
}

#[test]
fn fixed_offset_export_keeps_the_weekday_and_hour_in_the_written_frame() {
    const HABIT: &str = "01951111-0000-7000-8000-000000000021";
    let env = TestEnv::new();
    env.declare_root();
    env.write_config(r#"{"plan_component":"vtodo"}"#);
    env.write_actions(
        "next.habits.actions",
        &format!("[ ] Monday review @2026-11-09T00:15+05:30/2026-11-09T01:15+05:30 R:FREQ=WEEKLY;BYDAY=MO;BYHOUR=0;COUNT=2 #{HABIT}\n"),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let canonical = env.data_dir.join(format!("plans/{ROOT_ID}/{HABIT}.ics"));
    let event = fs::read_to_string(&canonical).unwrap();
    for line in [
        "BEGIN:VEVENT",
        "BEGIN:VTIMEZONE",
        "TZID:ClearHead-UTC+0530",
        "TZOFFSETFROM:+0530",
        "TZOFFSETTO:+0530",
        "DTSTART;TZID=ClearHead-UTC+0530:20261109T001500",
        "DTEND;TZID=ClearHead-UTC+0530:20261109T011500",
        "RRULE:FREQ=WEEKLY;BYDAY=MO;BYHOUR=0;COUNT=2",
    ] {
        assert!(event.lines().any(|actual| actual == line), "{event}");
    }

    let (_, zone) = event.split_once("BEGIN:VTIMEZONE").unwrap();
    assert!(
        !zone.contains("UID:") && !zone.contains("DTSTAMP:"),
        "{zone}"
    );

    let peer = canonical.with_file_name("peer-resource.ics");
    fs::rename(&canonical, &peer).unwrap();
    let edited = event.replace("SUMMARY:Monday review", "SUMMARY:Peer review");
    fs::write(&peer, &edited).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert_eq!(fs::read_to_string(peer).unwrap(), edited);
    assert!(!canonical.exists());
    assert!(!env.data_dir.join("charters/next.actions").exists());
}

#[test]
fn an_unsupported_zone_holds_only_its_habit_resource() {
    const HELD: &str = "01951111-0000-7000-8000-000000000041";
    const OTHER: &str = "01951111-0000-7000-8000-000000000042";
    let env = TestEnv::new();
    env.declare_root();
    let text = format!(
        "[ ] Review @2026-11-09T09:15 R:FREQ=DAILY #{HELD}\n[ ] Other @2026-11-10T09:15 R:FREQ=DAILY #{OTHER}\n"
    );
    env.write_actions("next.habits.actions", &text);
    let resource = format!("plans/{ROOT_ID}/peer-resource.ics");
    let peer = format!(
        concat!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\n",
            "BEGIN:VTIMEZONE\r\nTZID:Peer/Custom\r\nBEGIN:STANDARD\r\nDTSTART:19700101T000000\r\n",
            "TZOFFSETFROM:+0200\r\nTZOFFSETTO:+0200\r\nEND:STANDARD\r\nEND:VTIMEZONE\r\n",
            "BEGIN:VEVENT\r\nUID:{}\r\nSUMMARY:Review\r\nDTSTART;TZID=Peer/Custom:20261109T091500\r\n",
            "RRULE:FREQ=DAILY\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
        ),
        HELD
    );
    env.write_text(&resource, &peer);
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stderr(contains("unsupported TZID 'Peer/Custom'"))
        .stdout(contains("1 push, 0 pull"));
    assert_eq!(
        fs::read_to_string(env.data_dir.join(resource)).unwrap(),
        peer
    );
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        text
    );
    assert!(
        !env.data_dir
            .join(format!("plans/{ROOT_ID}/{HELD}.ics"))
            .exists()
    );
    assert!(
        env.data_dir
            .join(format!("plans/{ROOT_ID}/{OTHER}.ics"))
            .exists()
    );
}

fn materialize(env: &TestEnv, now: &str) -> usize {
    let result = clearhead_cli::filesystem::habits::apply_habits(
        &env.data_dir,
        now.parse().unwrap(),
        100,
        false,
    )
    .unwrap();
    assert!(result.refused.is_empty(), "{:?}", result.refused);
    result.occurrences
}

fn native_occurrence(env: &TestEnv, key: &str) -> clearhead_core::Action {
    use clearhead_core::domain::habit_slots::{SlotKey, occurrence_id};
    let id = occurrence_id(SERIES.parse().unwrap(), &key.parse::<SlotKey>().unwrap());
    clearhead_cli::filesystem::load_domain_model(&env.data_dir)
        .unwrap()
        .all_actions()
        .into_iter()
        .find(|action| action.id == id)
        .unwrap()
        .clone()
}

fn add_override(path: &std::path::Path, fields: &str) {
    let source = fs::read_to_string(path).unwrap();
    fs::write(path, source.replace("END:VCALENDAR", &format!(
        "BEGIN:VEVENT\r\nUID:{SERIES}\r\nDTSTAMP:20261101T000000Z\r\n{fields}\r\nEND:VEVENT\r\nEND:VCALENDAR"
    ))).unwrap();
}

#[test]
fn a_calendar_occurrence_rename_and_description_target_only_its_action() {
    let (env, path, definition) = series_fixture("2026-11-09", "$Original body$");
    assert_eq!(materialize(&env, "2026-11-11T12:00:00Z"), 3);
    let before = native_occurrence(&env, "D:2026-11-10");
    add_override(
        &path,
        "RECURRENCE-ID;VALUE=DATE:20261110\r\nSUMMARY:Phone rename\r\nDESCRIPTION:Budget $5 and [notes]",
    );
    let peer = fs::read_to_string(&path).unwrap();
    let snapshot = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success();
    assert_eq!(snapshot_tree(&env.data_dir), snapshot);
    env.command().args(["sync", "calendar"]).assert().success();
    let changed = native_occurrence(&env, "D:2026-11-10");
    let mut expected = before;
    expected.name = "Phone rename".into();
    expected.description = Some("Budget $5 and [notes]".into());
    assert_eq!(changed, expected);
    assert_eq!(native_occurrence(&env, "D:2026-11-09").name, "Review");
    assert_eq!(
        native_occurrence(&env, "D:2026-11-11")
            .description
            .as_deref(),
        Some("Original body")
    );
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        definition
    );
    assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    assert_series_stable(&env);
}

#[test]
fn a_moved_occurrence_keeps_its_original_slot_and_native_uuid_in_every_text_frame() {
    for (block, key, recurrence, start, end, moved) in [
        (
            "2026-11-09/2026-11-10",
            "D:2026-11-10",
            "RECURRENCE-ID;VALUE=DATE:20261110",
            "DTSTART;VALUE=DATE:20261120",
            "DTEND;VALUE=DATE:20261122",
            "2026-11-20/2026-11-21",
        ),
        (
            "2026-11-09T09:00/2026-11-09T10:00",
            "F:2026-11-10T09:00:00",
            "RECURRENCE-ID:20261110T090000",
            "DTSTART:20261120T110000",
            "DTEND:20261120T120000",
            "2026-11-20T11:00/2026-11-20T12:00",
        ),
        (
            "2026-11-09T09:00+00:00/2026-11-09T10:00+00:00",
            "U:2026-11-10T09:00:00Z",
            "RECURRENCE-ID:20261110T090000Z",
            "DTSTART:20261120T110000Z",
            "DTEND:20261120T120000Z",
            "2026-11-20T11:00Z/2026-11-20T12:00Z",
        ),
    ] {
        let (env, path, definition) = series_fixture(block, "$Original body$");
        assert_eq!(materialize(&env, "2026-11-11T12:00:00Z"), 3);
        let before = native_occurrence(&env, key);
        add_override(&path, &format!("{recurrence}\r\n{start}\r\n{end}"));
        env.command().args(["sync", "calendar"]).assert().success();
        let changed = native_occurrence(&env, key);
        assert_eq!(changed.id, before.id);
        assert_eq!(changed.native_occurrence, before.native_occurrence);
        assert_eq!(changed.name, before.name);
        assert_eq!(changed.due_date, before.due_date);
        assert_eq!(changed.planned.unwrap().to_string(), moved);
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
            definition
        );
        assert_eq!(materialize(&env, "2026-11-21T12:00:00Z"), 0);
        assert_series_stable(&env);
    }
}

#[test]
fn a_future_override_survives_sync_and_applies_when_its_moved_occurrence_arrives() {
    let (env, path, definition) = series_fixture("2026-11-09", "$Original body$");
    assert_eq!(materialize(&env, "2026-11-09T12:00:00Z"), 1);
    env.command().args(["sync", "calendar"]).assert().success();
    add_override(
        &path,
        "RECURRENCE-ID;VALUE=DATE:20261111\r\nDTSTART;VALUE=DATE:20261120\r\nDTEND;VALUE=DATE:20261122\r\nSUMMARY:Future rename\r\nDESCRIPTION:Future body",
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let sidecar = env.data_dir.join("charters/.next.json");
    let facts: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&sidecar).unwrap()).unwrap();
    assert!(
        facts["habits"][SERIES]["pending_overrides"]["D:2026-11-11"]
            .as_str()
            .unwrap()
            .contains("Future rename")
    );
    assert_series_stable(&env);
    // Catch-up consumes native sidecar facts, not a second read of the calendar.
    fs::remove_file(&path).unwrap();
    assert_eq!(materialize(&env, "2026-11-10T12:00:00Z"), 1);
    assert_eq!(
        materialize(&env, "2026-11-11T12:00:00Z"),
        0,
        "moved to the 20th"
    );
    assert_eq!(materialize(&env, "2026-11-20T12:00:00Z"), 1);
    // The occurrence now carries the edit, so the sidecar no longer holds it.
    let facts: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&sidecar).unwrap()).unwrap();
    assert!(
        facts["habits"][SERIES].get("pending_overrides").is_none(),
        "{facts}"
    );
    let changed = native_occurrence(&env, "D:2026-11-11");
    assert_eq!(changed.name, "Future rename");
    assert_eq!(changed.description.as_deref(), Some("Future body"));
    assert_eq!(
        changed.planned.unwrap().to_string(),
        "2026-11-20/2026-11-21"
    );
    assert_eq!(native_occurrence(&env, "D:2026-11-10").name, "Review");
    assert_eq!(materialize(&env, "2026-11-21T12:00:00Z"), 0);
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        definition
    );
}

#[test]
fn a_zoned_future_override_is_retained_byte_for_byte_and_repeat_sync_is_idle() {
    let (env, path, _) = series_fixture(
        "2026-11-09T09:00+05:30/2026-11-09T10:00+05:30",
        "$Original body$",
    );
    add_override(
        &path,
        "RECURRENCE-ID;TZID=ClearHead-UTC+0530:20261111T090000\r\nDTSTART;TZID=ClearHead-UTC+0530:20261120T110000\r\nDTEND;TZID=ClearHead-UTC+0530:20261120T120000\r\nSUMMARY:Future rename",
    );
    let peer = fs::read_to_string(&path).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    let sidecar = env.data_dir.join("charters/.next.json");
    let facts: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&sidecar).unwrap()).unwrap();
    let retained = facts["habits"][SERIES]["pending_overrides"]
        .as_object()
        .unwrap()
        .values()
        .next()
        .unwrap()
        .as_str()
        .unwrap();
    let zone = |source: &str| {
        source
            .split("BEGIN:VTIMEZONE")
            .nth(1)
            .unwrap()
            .split("END:VTIMEZONE")
            .next()
            .unwrap()
            .to_owned()
    };
    assert_eq!(zone(retained), zone(&peer));
    assert_eq!(retained.matches("BEGIN:VEVENT").count(), 1);
    let modified = fs::metadata(&sidecar).unwrap().modified().unwrap();
    assert_series_stable(&env);
    assert_eq!(
        fs::metadata(&sidecar).unwrap().modified().unwrap(),
        modified
    );
    fs::remove_file(&path).unwrap();
    assert_eq!(
        materialize(&env, "2026-11-11T12:00:00Z"),
        2,
        "moved to the 20th"
    );
    assert_eq!(materialize(&env, "2026-11-20T05:30:00Z"), 1);
    let changed = native_occurrence(&env, "U:2026-11-11T03:30:00Z");
    assert_eq!(changed.name, "Future rename");
    assert_eq!(
        changed.planned.unwrap().to_string(),
        "2026-11-20T11:00+05:30/2026-11-20T12:00+05:30"
    );
}

#[test]
fn unreadable_master_blocks_do_not_hold_safe_series_fields() {
    for bad_end in ["DURATION:PT1H", "DTEND:20261109T100000Z"] {
        let (env, path, original) =
            series_fixture("2026-11-09T09:00/2026-11-09T10:00", "$Original body$");
        let peer = fs::read_to_string(&path)
            .unwrap()
            .replace("DTEND:20261109T100000", bad_end)
            .replace("SUMMARY:Review", "SUMMARY:Phone rename")
            .replace("DESCRIPTION:Original body", "DESCRIPTION:New body")
            .replace("COUNT=3", "COUNT=4");
        fs::write(&path, &peer).unwrap();
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stderr(contains("block held"));
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
            original
                .replace("Review", "Phone rename")
                .replace("Original body", "New body")
                .replace("COUNT=3", "COUNT=4")
        );
        assert_eq!(fs::read_to_string(&path).unwrap(), peer);
        let snapshot = snapshot_tree(&env.data_dir);
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stderr(contains("block held"));
        assert_eq!(snapshot_tree(&env.data_dir), snapshot);
        // Holding an unreadable peer block must also prevent a local block push.
        let habits = env.data_dir.join("charters/next.habits.actions");
        fs::write(
            &habits,
            fs::read_to_string(&habits)
                .unwrap()
                .replace("T09:00", "T08:00"),
        )
        .unwrap();
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stderr(contains("block held"));
        assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    }
}

#[test]
fn an_unreadable_override_does_not_hold_the_master_or_other_occurrences() {
    for invalid in [
        "DTSTART:20261110T090000\r\nDURATION:PT1H",
        "DTSTART;TZID=Peer/Custom:20261110T090000",
    ] {
        let (env, path, original) = series_fixture("2026-11-09", "$Original body$");
        assert_eq!(materialize(&env, "2026-11-11T12:00:00Z"), 3);
        let before = native_occurrence(&env, "D:2026-11-10");
        add_override(
            &path,
            &format!("RECURRENCE-ID;VALUE=DATE:20261110\r\nSUMMARY:Held rename\r\n{invalid}"),
        );
        add_override(
            &path,
            "RECURRENCE-ID;VALUE=DATE:20261111\r\nSUMMARY:Safe occurrence",
        );
        let peer = fs::read_to_string(&path)
            .unwrap()
            .replace("SUMMARY:Review", "SUMMARY:Safe series");
        fs::write(&path, &peer).unwrap();
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stderr(contains("override held"));
        assert_eq!(native_occurrence(&env, "D:2026-11-10"), before);
        assert_eq!(
            native_occurrence(&env, "D:2026-11-11").name,
            "Safe occurrence"
        );
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
            original.replace("Review", "Safe series")
        );
        assert_eq!(fs::read_to_string(&path).unwrap(), peer);
        let snapshot = snapshot_tree(&env.data_dir);
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stderr(contains("override held"));
        assert_eq!(snapshot_tree(&env.data_dir), snapshot);
    }
}

#[test]
fn a_same_frame_block_pull_does_not_rewrite_unchanged_sidecar_facts() {
    let (env, path, _) = series_fixture("2026-11-09T09:00/2026-11-09T10:00", "");
    for day in ["12", "13"] {
        let peer = fs::read_to_string(&path)
            .unwrap()
            .replace("20261109", &format!("202611{day}"))
            .replace("20261112", &format!("202611{day}"));
        fs::write(&path, peer).unwrap();
        let sidecar = env.data_dir.join("charters/.next.json");
        let before = if day == "13" {
            Some((
                fs::read(&sidecar).unwrap(),
                fs::metadata(&sidecar).unwrap().modified().unwrap(),
            ))
        } else {
            None
        };
        env.command().args(["sync", "calendar"]).assert().success();
        if let Some((bytes, modified)) = before {
            assert_eq!(fs::read(&sidecar).unwrap(), bytes);
            assert_eq!(
                fs::metadata(&sidecar).unwrap().modified().unwrap(),
                modified
            );
        }
    }
}

#[test]
fn occurrence_conflicts_resolve_by_action_uuid_and_share_the_series_calendar_write() {
    let (env, path, _) = series_fixture("2026-11-09", "$Original body$");
    assert_eq!(materialize(&env, "2026-11-11T12:00:00Z"), 3);
    env.command().args(["sync", "calendar"]).assert().success();
    add_override(
        &path,
        "RECURRENCE-ID;VALUE=DATE:20261110\r\nSUMMARY:Phone rename\r\nDESCRIPTION:First body",
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let id = native_occurrence(&env, "D:2026-11-10").id.to_string();
    let actions = env.data_dir.join("charters/next.actions");
    let local = fs::read_to_string(&actions)
        .unwrap()
        .replace("Phone rename", "Local rename");
    fs::write(&actions, local).unwrap();
    let habits = env.data_dir.join("charters/next.habits.actions");
    let local = fs::read_to_string(&habits)
        .unwrap()
        .replace("Review", "Local series");
    fs::write(&habits, local).unwrap();
    let peer = fs::read_to_string(&path)
        .unwrap()
        .replace("SUMMARY:Phone rename", "SUMMARY:Remote rename")
        .replace("DESCRIPTION:First body", "DESCRIPTION:Second body");
    fs::write(&path, peer).unwrap();
    env.command().args(["sync", "calendar"]).assert().code(2);
    assert_eq!(native_occurrence(&env, "D:2026-11-10").name, "Local rename");
    assert_eq!(
        native_occurrence(&env, "D:2026-11-10")
            .description
            .as_deref(),
        Some("Second body")
    );
    env.command()
        .args([
            "sync",
            "calendar",
            "--conflict",
            "action",
            "--action",
            &format!("#{id}"),
        ])
        .assert()
        .success();
    let calendar = fs::read_to_string(&path).unwrap();
    assert!(calendar.contains("SUMMARY:Local rename"), "{calendar}");
    assert!(calendar.contains("SUMMARY:Local series"), "{calendar}");
    assert!(
        calendar.contains("RECURRENCE-ID;VALUE=DATE:20261110"),
        "{calendar}"
    );
    assert_series_stable(&env);
}

#[test]
fn a_utc_anchor_stays_utc_and_an_unzoned_one_takes_the_host_zone() {
    // Decision 77: a time without a zone is in the sync host's zone.
    for (offset, dtstart, zoned) in [
        ("", "DTSTART;TZID=America/Los_Angeles:20261109T091500", true),
        ("+00:00", "DTSTART:20261109T091500Z", false),
    ] {
        const HABIT: &str = "01951111-0000-7000-8000-000000000031";
        let env = TestEnv::new();
        env.declare_root();
        env.write_actions(
            "next.habits.actions",
            &format!("[ ] Review @2026-11-09T09:15{offset} R:FREQ=DAILY #{HABIT}\n"),
        );
        env.command()
            .env("TZ", "America/Los_Angeles")
            .args(["sync", "calendar"])
            .assert()
            .success();
        let event =
            fs::read_to_string(env.data_dir.join(format!("plans/{ROOT_ID}/{HABIT}.ics"))).unwrap();
        assert!(event.lines().any(|line| line == dtstart), "{event}");
        assert_eq!(event.contains("VTIMEZONE"), zoned, "{event}");
    }
}

/// The VEVENT holding `line`, as its sorted lines.
fn component_with<'a>(ics: &'a str, line: &str) -> Vec<&'a str> {
    let found: Vec<_> = meaning(ics)
        .into_iter()
        .filter(|component| component.contains(&"BEGIN:VEVENT") && component.contains(&line))
        .collect();
    assert_eq!(found.len(), 1, "one VEVENT with {line} in:\n{ics}");
    found.into_iter().next().unwrap()
}

fn update_occurrence(env: &TestEnv, key: &str, args: &[&str]) {
    let id = format!("#{}", native_occurrence(env, key).id);
    env.command()
        .args(["update", "action", &id])
        .args(args)
        .assert()
        .success();
}

#[test]
fn a_local_occurrence_rename_reaches_the_calendar_as_an_override_of_its_slot_in_every_frame() {
    for (block, key, recurrence, start) in [
        (
            "2026-11-09",
            "D:2026-11-10",
            "RECURRENCE-ID;VALUE=DATE:20261110",
            "DTSTART;VALUE=DATE:20261110",
        ),
        (
            "2026-11-09T09:00/2026-11-09T10:00",
            "F:2026-11-10T09:00:00",
            "RECURRENCE-ID:20261110T090000",
            "DTSTART:20261110T090000",
        ),
        (
            "2026-11-09T09:00Z/2026-11-09T10:00Z",
            "U:2026-11-10T09:00:00Z",
            "RECURRENCE-ID:20261110T090000Z",
            "DTSTART:20261110T090000Z",
        ),
        (
            "2026-11-09T09:00+05:30/2026-11-09T10:00+05:30",
            "U:2026-11-10T03:30:00Z",
            "RECURRENCE-ID;TZID=ClearHead-UTC+0530:20261110T090000",
            "DTSTART;TZID=ClearHead-UTC+0530:20261110T090000",
        ),
    ] {
        let (env, path, definition) = series_fixture(block, "$Original body$");
        assert_eq!(materialize(&env, "2026-11-11T12:00:00Z"), 3);
        let master = component_with(
            &fs::read_to_string(&path).unwrap(),
            "RRULE:FREQ=DAILY;COUNT=3",
        )
        .into_iter()
        .map(str::to_owned)
        .collect::<Vec<_>>();
        update_occurrence(&env, key, &["--name", "Local rename"]);
        let local = native_occurrence(&env, key);
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stdout(contains("push"));
        let written = fs::read_to_string(&path).unwrap();
        let occurrence = component_with(&written, recurrence);
        assert!(occurrence.contains(&"SUMMARY:Local rename"), "{written}");
        assert!(
            occurrence.contains(&"DESCRIPTION:Original body"),
            "{written}"
        );
        assert!(occurrence.contains(&start), "{written}");
        assert!(
            !occurrence.iter().any(|line| line.starts_with("RRULE")),
            "{written}"
        );
        assert_eq!(
            component_with(&written, "RRULE:FREQ=DAILY;COUNT=3"),
            master.iter().map(String::as_str).collect::<Vec<_>>(),
            "the master is unchanged"
        );
        assert_eq!(native_occurrence(&env, key), local);
        let neighbour = key.replace("2026-11-10", "2026-11-09");
        assert_eq!(native_occurrence(&env, &neighbour).name, "Review");
        assert_eq!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
            definition
        );
        assert_series_stable(&env);
    }
}

#[test]
fn a_local_occurrence_description_or_block_edit_reaches_the_calendar_as_an_override() {
    for (args, expected) in [
        (["--description", "Local body"], "DESCRIPTION:Local body"),
        (
            ["--scheduled-at", "2026-11-10T11:00/2026-11-10T12:00"],
            "DTSTART:20261110T110000",
        ),
    ] {
        let (env, path, _) = series_fixture("2026-11-09T09:00/2026-11-09T10:00", "$Original body$");
        assert_eq!(materialize(&env, "2026-11-11T12:00:00Z"), 3);
        update_occurrence(&env, "F:2026-11-10T09:00:00", &args);
        let local = native_occurrence(&env, "F:2026-11-10T09:00:00");
        env.command().args(["sync", "calendar"]).assert().success();
        let written = fs::read_to_string(&path).unwrap();
        let occurrence = component_with(&written, "RECURRENCE-ID:20261110T090000");
        assert!(occurrence.contains(&expected), "{written}");
        assert!(occurrence.contains(&"SUMMARY:Review"), "{written}");
        assert_eq!(native_occurrence(&env, "F:2026-11-10T09:00:00"), local);
        assert_series_stable(&env);
    }
}

#[test]
fn a_calendar_series_rename_leaves_existing_occurrences_alone() {
    let (env, path, _) = series_fixture("2026-11-09", "");
    assert_eq!(materialize(&env, "2026-11-11T12:00:00Z"), 3);
    let peer = fs::read_to_string(&path)
        .unwrap()
        .replace("SUMMARY:Review", "SUMMARY:Phone series rename");
    fs::write(&path, &peer).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert_eq!(native_occurrence(&env, "D:2026-11-10").name, "Review");
    assert_eq!(fs::read_to_string(&path).unwrap(), peer);
    assert_series_stable(&env);
}

/// A series the phone keeps in an IANA zone: pull its zone, then catch up.
fn la_series(env: &TestEnv, path: &std::path::Path) {
    let peer = fs::read_to_string(path).unwrap().replace(
        "DTSTART:20261030T090000",
        "DTSTART;TZID=America/Los_Angeles:20261030T090000\r\nDTEND;TZID=America/Los_Angeles:20261030T100000",
    );
    fs::write(path, &peer).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
}

#[test]
fn an_iana_series_generates_occurrences_and_an_occurrence_rename_keeps_its_zone_across_dst() {
    let (env, path, _) = series_fixture("2026-10-30T09:00", "");
    la_series(&env, &path);
    assert_eq!(materialize(&env, "2026-11-03T20:00:00Z"), 3);
    // 2026-11-01 is after the fall-back: 09:00 PST is 17:00Z.
    let key = "U:2026-11-01T17:00:00Z";
    assert_eq!(
        native_occurrence(&env, key).planned.unwrap().to_string(),
        "2026-11-01T09:00-08:00/2026-11-01T10:00-08:00"
    );
    update_occurrence(&env, key, &["--name", "Local rename"]);
    env.command().args(["sync", "calendar"]).assert().success();
    let written = fs::read_to_string(&path).unwrap();
    let occurrence = component_with(
        &written,
        "RECURRENCE-ID;TZID=America/Los_Angeles:20261101T090000",
    );
    assert!(occurrence.contains(&"SUMMARY:Local rename"), "{written}");
    assert!(
        occurrence.contains(&"DTSTART;TZID=America/Los_Angeles:20261101T090000"),
        "{written}"
    );
    assert_series_stable(&env);
}

#[test]
fn a_date_the_phone_adds_to_a_series_becomes_an_occurrence() {
    let (env, path, _) = series_fixture("2026-10-30T09:00", "");
    la_series(&env, &path);
    let peer = fs::read_to_string(&path).unwrap().replace(
        "RRULE:",
        "RDATE;TZID=America/Los_Angeles:20261105T090000\r\nRRULE:",
    );
    fs::write(&path, &peer).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert_eq!(materialize(&env, "2026-11-06T00:00:00Z"), 4);
    assert_eq!(
        native_occurrence(&env, "U:2026-11-05T17:00:00Z")
            .planned
            .unwrap()
            .to_string(),
        "2026-11-05T09:00-08:00/2026-11-05T10:00-08:00"
    );
    assert_series_stable(&env);
}

const PHONE_SERIES: &str = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//phone//EN\r\nBEGIN:VEVENT\r\nUID:phone-series@example\r\nDTSTAMP:20261001T000000Z\r\nDTSTART;TZID=America/Los_Angeles:20261030T090000\r\nDTEND;TZID=America/Los_Angeles:20261030T100000\r\nRRULE:FREQ=DAILY;COUNT=5\r\nEXDATE;TZID=America/Los_Angeles:20261031T090000\r\nSUMMARY:Stretch\r\nDESCRIPTION:Ten minutes\\, slowly\r\nBEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT5M\r\nDESCRIPTION:Stretch\r\nEND:VALARM\r\nEND:VEVENT\r\nBEGIN:VEVENT\r\nUID:phone-series@example\r\nDTSTAMP:20261001T000000Z\r\nRECURRENCE-ID;TZID=America/Los_Angeles:20261102T090000\r\nDTSTART;TZID=America/Los_Angeles:20261102T110000\r\nDTEND;TZID=America/Los_Angeles:20261102T120000\r\nSUMMARY:Stretch long\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";

fn occurrence_at(env: &TestEnv, key: &str) -> clearhead_core::Action {
    clearhead_cli::filesystem::load_domain_model(&env.data_dir)
        .unwrap()
        .all_actions()
        .into_iter()
        .find(|action| {
            action
                .native_occurrence
                .as_ref()
                .is_some_and(|o| o.occurrence_key == key)
        })
        .unwrap_or_else(|| panic!("no occurrence {key}"))
        .clone()
}

#[test]
fn a_recurring_event_made_on_the_phone_becomes_a_habit_that_generates_its_slots() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions("next.actions", "");
    let path = env
        .data_dir
        .join(format!("plans/{ROOT_ID}/phone-series.ics"));
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(&path, PHONE_SERIES).unwrap();

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("pull calendar → new habit: Stretch #"));
    // The calendar is left as the phone wrote it.
    assert_eq!(fs::read_to_string(&path).unwrap(), PHONE_SERIES);
    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert!(habits.starts_with("[ ] Stretch $Ten minutes, slowly$ @2026-10-30T09:00-07:00/2026-10-30T10:00-07:00 R:FREQ=DAILY;COUNT=5 #"), "{habits}");
    let sidecar = fs::read_to_string(env.data_dir.join("charters/.next.json")).unwrap();
    assert!(
        sidecar.contains("\"uid\": \"phone-series@example\""),
        "{sidecar}"
    );
    assert!(
        sidecar.contains("\"frame\": \"America/Los_Angeles\""),
        "{sidecar}"
    );
    assert_series_stable(&env);

    // Oct 30, Nov 1, Nov 2 and Nov 3 have arrived; Oct 31 was deleted on the phone.
    assert_eq!(materialize(&env, "2026-11-04T00:00:00Z"), 4);
    let moved = occurrence_at(&env, "U:2026-11-02T17:00:00Z");
    assert_eq!(moved.name, "Stretch long");
    assert_eq!(
        moved.planned.unwrap().to_string(),
        "2026-11-02T11:00-08:00/2026-11-02T12:00-08:00"
    );
    assert_eq!(
        occurrence_at(&env, "U:2026-11-03T17:00:00Z")
            .planned
            .unwrap()
            .to_string(),
        "2026-11-03T09:00-08:00/2026-11-03T10:00-08:00"
    );
    assert_series_stable(&env);
}

#[test]
fn a_recurring_event_a_habit_already_claims_is_not_taken_in_again() {
    let (env, path, text) = series_fixture("2026-11-09", "");
    let sidecar = env.data_dir.join("charters/.next.json");
    let before = fs::read_to_string(&sidecar).ok();
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(predicates::prelude::PredicateBooleanExt::not(contains(
            "new habit",
        )));
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        text
    );
    assert_eq!(fs::read_to_string(&sidecar).ok(), before);
    assert!(path.exists());
}

#[test]
fn a_habit_deleted_here_is_not_taken_back_in_from_its_calendar_series() {
    let (env, path, _) = series_fixture("2026-11-09", "");
    let habits = env.data_dir.join("charters/next.habits.actions");
    fs::write(&habits, "").unwrap();
    for _ in 0..2 {
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stdout(predicates::prelude::PredicateBooleanExt::not(contains(
                "new habit",
            )));
        assert_eq!(fs::read_to_string(&habits).unwrap(), "");
    }
    assert!(path.exists());
}

/// Sync twice and check each run warns with `warning` and changes nothing.
fn assert_held(env: &TestEnv, warning: &str) {
    let before = snapshot_tree(&env.data_dir);
    for _ in 0..2 {
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stderr(contains(warning))
            .stdout(predicates::prelude::PredicateBooleanExt::not(contains(
                "new habit",
            )));
        assert_eq!(snapshot_tree(&env.data_dir), before);
    }
}

const PHONE_TASK_SERIES: &str = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//phone//EN\r\nBEGIN:VTODO\r\nUID:phone-task@example\r\nDTSTAMP:20261001T000000Z\r\nDTSTART:20261030T090000Z\r\nDUE:20261030T100000Z\r\nRRULE:FREQ=DAILY;COUNT=5\r\nSUMMARY:Water plants\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";

#[test]
fn a_recurring_task_on_the_calendar_is_left_alone_with_a_warning() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions("next.actions", "");
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/phone-task.ics"));
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    // An already-synced calendar, so the store and collection name exist.
    env.command().args(["sync", "calendar"]).assert().success();
    fs::write(&path, PHONE_TASK_SERIES).unwrap();

    assert_held(&env, &format!("plans/{ROOT_ID}/phone-task.ics"));
    assert_eq!(fs::read_to_string(&path).unwrap(), PHONE_TASK_SERIES);
    assert!(!env.data_dir.join("charters/next.habits.actions").exists());
}

const OTHER_SERIES: &str = "01951111-0000-7000-8000-000000000093";

/// Two synced Habits, so deleting one series leaves the collection's sync
/// history visible to the lost-calendar guard; occurrences of SERIES exist.
fn two_synced_series() -> (TestEnv, std::path::PathBuf) {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.habits.actions",
        &format!(
            "[ ] Review @2026-11-09 R:FREQ=DAILY;COUNT=3 #{SERIES}\n[ ] Plan @2026-11-09 R:FREQ=WEEKLY #{OTHER_SERIES}\n"
        ),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    assert_eq!(materialize(&env, "2026-11-10T12:00:00Z"), 3);
    env.command().args(["sync", "calendar"]).assert().success();
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics"));
    assert!(path.exists());
    (env, path)
}

fn habit_row(env: &TestEnv, id: &str) -> String {
    fs::read_to_string(env.data_dir.join("charters/next.habits.actions"))
        .unwrap()
        .lines()
        .find(|line| line.contains(id))
        .unwrap()
        .to_owned()
}

#[test]
fn a_series_deleted_from_the_calendar_completes_its_habit_and_stays_deleted() {
    let (env, path) = two_synced_series();
    let other = habit_row(&env, OTHER_SERIES);
    fs::remove_file(&path).unwrap();

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains(format!("Habit completed: Review #{SERIES}")));

    let row = habit_row(&env, SERIES);
    assert!(row.starts_with("[x] Review"), "{row}");
    assert!(row.contains(" %20"), "{row}");
    assert!(
        !path.exists(),
        "a closed Habit's deleted series is not re-created"
    );
    for key in ["D:2026-11-09", "D:2026-11-10"] {
        let occurrence = native_occurrence(&env, key);
        assert_eq!(
            occurrence.state,
            clearhead_core::ActionState::NotStarted,
            "{key}"
        );
    }
    assert_eq!(habit_row(&env, OTHER_SERIES), other);
    assert_series_stable(&env);
}

#[test]
fn a_reopened_habit_publishes_its_series_again() {
    reopen_after_deletion(false);
}

/// The waiting move went with the deleted series, so it holds nothing back.
#[test]
fn a_reopened_habit_publishes_its_series_again_after_a_move_was_waiting() {
    reopen_after_deletion(true);
}

fn reopen_after_deletion(move_waiting: bool) {
    let (env, path) = two_synced_series();
    if move_waiting {
        add_override(
            &path,
            "RECURRENCE-ID;VALUE=DATE:20261111\r\nDTSTART;VALUE=DATE:20261120\r\nDTEND;VALUE=DATE:20261121\r\nSUMMARY:Review",
        );
        env.command().args(["sync", "calendar"]).assert().success();
        assert!(habit_facts(&env).get("pending_overrides").is_some());
    }
    fs::remove_file(&path).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    let habits = env.data_dir.join("charters/next.habits.actions");
    let source = fs::read_to_string(&habits).unwrap();
    let row = habit_row(&env, SERIES);
    let reopened = format!("[ ] Review @2026-11-09 R:FREQ=DAILY;COUNT=3 #{SERIES}");
    fs::write(&habits, source.replace(&row, &reopened)).unwrap();

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains(format!(
            "push habit → calendar series created: #{SERIES}"
        )));
    assert!(path.exists());
}

fn write_event(env: &TestEnv, uid: &str, fields: &str) {
    fs::write(
        env.data_dir.join(format!("plans/{ROOT_ID}/{uid}.ics")),
        format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//test//EN\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nDTSTAMP:20261101T000000Z\r\n{fields}\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
        ),
    )
    .unwrap();
}

#[test]
fn a_new_uid_is_a_new_one_off_even_when_a_synced_series_was_deleted_in_the_same_sync() {
    let (env, path) = two_synced_series();
    fs::remove_file(&path).unwrap();
    write_event(
        &env,
        "replacement-uid",
        "DTSTART;VALUE=DATE:20261110\r\nSUMMARY:Review",
    );

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains(format!("Habit completed: Review #{SERIES}")))
        .stdout(contains("pull calendar → new action: Review"));

    assert!(habit_row(&env, SERIES).starts_with("[x] Review"));
    let model = clearhead_cli::filesystem::load_domain_model(&env.data_dir).unwrap();
    let new = model
        .all_actions()
        .into_iter()
        .filter(|a| a.name == "Review" && a.native_occurrence.is_none())
        .collect::<Vec<_>>();
    assert_eq!(new.len(), 1, "{new:?}");
    assert_ne!(new[0].id.to_string(), SERIES);
    assert_series_stable(&env);
}

#[test]
fn a_new_uid_is_a_new_habit_even_when_a_synced_series_was_cut_short_in_the_same_sync() {
    let (env, path) = two_synced_series();
    let source = fs::read_to_string(&path).unwrap();
    fs::write(
        &path,
        source.replace(
            "RRULE:FREQ=DAILY;COUNT=3",
            "RRULE:FREQ=DAILY;UNTIL=20261110",
        ),
    )
    .unwrap();
    write_event(
        &env,
        "continuation-uid",
        "DTSTART;VALUE=DATE:20261111\r\nSUMMARY:Review\r\nRRULE:FREQ=DAILY;COUNT=2",
    );

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("pull calendar → new habit: Review"));

    let original = habit_row(&env, SERIES);
    assert!(original.starts_with("[ ] Review"), "{original}");
    assert!(
        original.contains("R:FREQ=DAILY;UNTIL=20261110"),
        "{original}"
    );
    let habits = fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap();
    assert_eq!(
        habits.lines().filter(|l| l.contains("] Review")).count(),
        2,
        "{habits}"
    );
    assert_series_stable(&env);
}

#[test]
fn a_calendar_rule_edit_right_after_the_first_push_is_pulled() {
    for (written, edited) in [
        ("FREQ=WEEKLY", "FREQ=WEEKLY;INTERVAL=2"),
        ("FREQ=WEEKLY", "FREQ=WEEKLY;UNTIL=20270201T090000"),
    ] {
        let env = TestEnv::new();
        env.declare_root();
        let text = format!("[=] Review @2026-12-01T09:00 R:{written} #{SERIES}\n");
        env.write_actions("next.habits.actions", &text);
        env.command().args(["sync", "calendar"]).assert().success();
        let path = env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics"));
        let peer = fs::read_to_string(&path)
            .unwrap()
            .replace(&format!("RRULE:{written}"), &format!("RRULE:{edited}"));
        fs::write(&path, &peer).unwrap();
        env.command()
            .args(["sync", "calendar"])
            .assert()
            .success()
            .stdout(contains("0 push, 1 pull"));
        assert!(
            fs::read_to_string(env.data_dir.join("charters/next.habits.actions"))
                .unwrap()
                .contains(&format!("R:{edited}"))
        );
    }
}

#[test]
fn habits_applied_before_the_first_sync_still_sync() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.habits.actions",
        &format!("[ ] Review @2026-12-01T09:00 R:FREQ=WEEKLY;COUNT=3 #{SERIES}\n"),
    );
    assert_eq!(materialize(&env, "2026-12-16T00:00:00Z"), 3);
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("push habit → calendar series created"));
    assert_series_stable(&env);

    // An occurrence generated before the first push still takes a phone edit.
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{SERIES}.ics"));
    let peer = fs::read_to_string(&path).unwrap().replace(
        "END:VCALENDAR",
        &format!("BEGIN:VEVENT\r\nUID:{SERIES}\r\nDTSTAMP:20261216T000000Z\r\nRECURRENCE-ID:20261208T090000\r\nDTSTART:20261208T090000\r\nSUMMARY:Review on the phone\r\nEND:VEVENT\r\nEND:VCALENDAR"),
    );
    fs::write(&path, peer).unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    assert_eq!(
        native_occurrence(&env, "F:2026-12-08T09:00:00").name,
        "Review on the phone"
    );
    assert_series_stable(&env);
}

#[test]
fn a_calendar_end_equal_to_the_start_leaves_the_habit_unchanged() {
    // RFC 5545 3.6.1: a DATE-TIME DTSTART without DTEND ends at its start, so a
    // calendar adding DTEND equal to DTSTART has not changed the block.
    let (env, path, original) = series_fixture("2026-11-09T12:00", "$note$");
    let peer = fs::read_to_string(&path).unwrap();
    let start = peer
        .lines()
        .find(|line| line.starts_with("DTSTART"))
        .unwrap()
        .to_owned();
    let end = start.replacen("DTSTART", "DTEND", 1);
    fs::write(
        &path,
        peer.replacen(&format!("{start}\r\n"), &format!("{start}\r\n{end}\r\n"), 1),
    )
    .unwrap();

    env.command().args(["sync", "calendar"]).assert().success();

    let text_path = env.data_dir.join("charters/next.habits.actions");
    assert_eq!(fs::read_to_string(&text_path).unwrap(), original);
    assert_series_stable(&env);
}

#[test]
fn a_zoned_move_of_a_floating_occurrence_lands_in_the_host_zone() {
    // Decision 77: a time without a zone is in the sync host's zone, so a
    // RECURRENCE-ID with a zone names the slot at that moment there, and the
    // moved block comes in as host-zone time without a zone.
    let (env, path, definition) = series_fixture("2026-11-09T12:00", "$note$");
    assert_eq!(materialize(&env, "2026-11-12T12:00:00Z"), 3);
    add_override(
        &path,
        "RECURRENCE-ID;TZID=America/New_York:20261110T150000\r\nDTSTART;TZID=America/New_York:20261110T120000\r\nDTEND;TZID=America/New_York:20261110T123000\r\nSUMMARY:Review",
    );

    env.command()
        .env("TZ", "America/Los_Angeles")
        .args(["sync", "calendar"])
        .assert()
        .success();

    let planned = native_occurrence(&env, "F:2026-11-10T12:00:00")
        .planned
        .expect("the occurrence stays scheduled");
    let wall = |text: &str| chrono::NaiveDateTime::parse_from_str(text, "%Y-%m-%dT%H:%M").unwrap();
    assert_eq!(
        (planned.start.local, planned.start.offset),
        (wall("2026-11-10T09:00"), None)
    );
    let end = planned.end.expect("the move keeps its end");
    assert_eq!((end.local, end.offset), (wall("2026-11-10T09:30"), None));
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        definition
    );
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .env("TZ", "America/Los_Angeles")
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn a_zoned_move_waiting_for_its_floating_occurrence_lands_when_it_is_stamped() {
    // The move arrives before the occurrence exists, as a phone can move any
    // future slot; it waits under the host-zone slot and lands on stamping.
    let (env, path, _) = series_fixture("2026-11-09T12:00", "$note$");
    add_override(
        &path,
        "RECURRENCE-ID;TZID=America/New_York:20261110T150000\r\nDTSTART;TZID=America/New_York:20261110T120000\r\nDTEND;TZID=America/New_York:20261110T123000\r\nSUMMARY:Review",
    );
    let la = |args: &[&str]| {
        env.command()
            .env("TZ", "America/Los_Angeles")
            .args(args)
            .assert()
            .success();
    };
    la(&["sync", "calendar"]);
    la(&["apply", "habits"]);

    let planned = native_occurrence(&env, "F:2026-11-10T12:00:00")
        .planned
        .expect("the occurrence stays scheduled");
    let wall = |text: &str| chrono::NaiveDateTime::parse_from_str(text, "%Y-%m-%dT%H:%M").unwrap();
    assert_eq!(
        (planned.start.local, planned.start.offset),
        (wall("2026-11-10T09:00"), None)
    );
    assert_eq!(
        native_occurrence(&env, "F:2026-11-11T12:00:00")
            .planned
            .unwrap()
            .start
            .local,
        wall("2026-11-11T12:00")
    );
}

/// The DTSTART line's parameters and a wall time in the series' own form.
fn recurrence_line(path: &std::path::Path, name: &str, wall: &str) -> String {
    let source = fs::read_to_string(path).unwrap();
    let start = source
        .lines()
        .find(|line| line.starts_with("DTSTART"))
        .unwrap();
    let (head, _) = start.split_once(':').unwrap();
    format!("{}:{wall}", head.replacen("DTSTART", name, 1))
}

#[test]
fn an_occurrence_moved_earlier_arrives_at_its_new_time() {
    let (env, path, _) = series_fixture("2026-11-09T12:00", "$note$");
    add_override(
        &path,
        &format!(
            "{}\r\n{}\r\nSUMMARY:Review",
            recurrence_line(&path, "RECURRENCE-ID", "20261111T120000"),
            recurrence_line(&path, "DTSTART", "20261110T150000"),
        ),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    assert_eq!(
        materialize(&env, "2026-11-10T14:00:00Z"),
        2,
        "not before its new time"
    );
    assert_eq!(
        materialize(&env, "2026-11-10T15:00:00Z"),
        1,
        "at its new time, before its slot"
    );
    let planned = native_occurrence(&env, "F:2026-11-11T12:00:00")
        .planned
        .unwrap();
    assert_eq!(planned.start.local.to_string(), "2026-11-10 15:00:00");
    assert!(habit_facts(&env).get("pending_overrides").is_none());
    assert_eq!(materialize(&env, "2026-11-12T00:00:00Z"), 0);
}

#[test]
fn a_dated_occurrence_moved_earlier_or_later_arrives_on_its_new_day() {
    let (env, path, _) = series_fixture("2026-11-09", "$note$");
    add_override(
        &path,
        "RECURRENCE-ID;VALUE=DATE:20261110\r\nDTSTART;VALUE=DATE:20261112\r\nDTEND;VALUE=DATE:20261113\r\nSUMMARY:Later",
    );
    add_override(
        &path,
        "RECURRENCE-ID;VALUE=DATE:20261111\r\nDTSTART;VALUE=DATE:20261109\r\nDTEND;VALUE=DATE:20261110\r\nSUMMARY:Earlier",
    );
    env.command().args(["sync", "calendar"]).assert().success();
    // On the 9th: its own slot and the one moved to it, not the one moved away.
    assert_eq!(materialize(&env, "2026-11-09T12:00:00Z"), 2);
    assert_eq!(native_occurrence(&env, "D:2026-11-11").name, "Earlier");
    assert_eq!(
        materialize(&env, "2026-11-11T12:00:00Z"),
        0,
        "the 10th moved to the 12th"
    );
    assert_eq!(materialize(&env, "2026-11-12T12:00:00Z"), 1);
    assert_eq!(native_occurrence(&env, "D:2026-11-10").name, "Later");
}

fn sync_output(env: &TestEnv) -> String {
    let output = env
        .command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .get_output()
        .clone();
    String::from_utf8_lossy(&output.stdout).into_owned() + &String::from_utf8_lossy(&output.stderr)
}

fn habit_facts(env: &TestEnv) -> serde_json::Value {
    let sidecar = env.data_dir.join("charters/.next.json");
    let Ok(text) = fs::read_to_string(sidecar) else {
        return serde_json::Value::Null;
    };
    let facts: serde_json::Value = serde_json::from_str(&text).unwrap();
    facts["habits"][SERIES].clone()
}

#[test]
fn an_override_that_names_no_occurrence_is_held_and_reported() {
    // The series has three days from 2026-11-09; the phone names a fourth.
    let (env, path, definition) = series_fixture("2026-11-09", "$Original body$");
    add_override(
        &path,
        "RECURRENCE-ID;VALUE=DATE:20261115\r\nDTSTART;VALUE=DATE:20261120\r\nDTEND;VALUE=DATE:20261121\r\nSUMMARY:Stray",
    );
    let peer = fs::read_to_string(&path).unwrap();

    let shown = sync_output(&env);

    assert!(shown.contains("names no occurrence"), "{shown}");
    assert!(shown.contains("D:2026-11-15"), "{shown}");
    assert!(habit_facts(&env).get("pending_overrides").is_none());
    assert_eq!(
        fs::read_to_string(&path).unwrap(),
        peer,
        "held on the calendar"
    );
    assert_eq!(materialize(&env, "2026-11-21T12:00:00Z"), 3);
    assert!(
        !fs::read_to_string(env.data_dir.join("charters/next.actions"))
            .unwrap()
            .contains("Stray")
    );
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/next.habits.actions")).unwrap(),
        definition
    );
    let before = snapshot_tree(&env.data_dir);
    assert!(
        sync_output(&env).contains("names no occurrence"),
        "reported on every sync"
    );
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn a_waiting_override_that_names_no_occurrence_is_dropped_and_reported() {
    // As an earlier release could leave one: keyed in another frame.
    let (env, _, _) = series_fixture("2026-11-09", "$Original body$");
    assert_eq!(materialize(&env, "2026-11-09T12:00:00Z"), 1);
    env.command().args(["sync", "calendar"]).assert().success();
    let sidecar = env.data_dir.join("charters/.next.json");
    let mut facts: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&sidecar).unwrap()).unwrap();
    facts["habits"][SERIES]["pending_overrides"] = serde_json::json!({
        "U:2026-11-13T20:00:00Z": "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nEND:VCALENDAR\r\n"
    });
    fs::write(&sidecar, serde_json::to_string_pretty(&facts).unwrap()).unwrap();

    let shown = sync_output(&env);

    assert!(shown.contains("U:2026-11-13T20:00:00Z"), "{shown}");
    assert!(shown.contains("names no occurrence"), "{shown}");
    assert!(habit_facts(&env).get("pending_overrides").is_none());
    assert_series_stable(&env);
}
