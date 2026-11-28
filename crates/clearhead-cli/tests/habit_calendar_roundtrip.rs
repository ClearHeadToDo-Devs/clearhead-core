mod common;

use std::fs;

use common::{TestEnv, snapshot_tree};
use predicates::str::contains;

#[test]
fn sync_exports_one_recurring_event_from_a_native_habit() {
    const HABIT: &str = "01951111-0000-7000-8000-000000000011";
    const STEP: &str = "01951111-0000-7000-8000-000000000012";
    let env = TestEnv::new();
    let definition = format!(
        "[=] Review $Weekly checklist$ @2026-11-05/2026-11-06 R:FREQ=WEEKLY;COUNT=2 :2026-11-09 !2 +work #{HABIT}\n  >[ ] Template step #{STEP}\n"
    );
    env.write_actions("review.habits.actions", &definition);
    let actions = "[ ] Unscheduled #01951111-0000-7000-8000-000000000013\n";
    env.write_actions("review.actions", actions);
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
    let path = env.data_dir.join(format!("plans/review/{HABIT}.ics"));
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
    let path = env.data_dir.join(format!("plans/next/{HABIT}.ics"));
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
        fs::read_to_string(&path).unwrap(),
        peer.replace("SUMMARY:Review", "SUMMARY:Weekly review")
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
        .args(["--conflict", "calendar", "--action", HABIT])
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
    env.write_config(r#"{"plan_component":"vtodo"}"#);
    env.write_actions(
        "next.habits.actions",
        &format!("[ ] Monday review @2026-11-09T00:15+05:30/2026-11-09T01:15+05:30 R:FREQ=WEEKLY;BYDAY=MO;BYHOUR=0;COUNT=2 #{HABIT}\n"),
    );
    env.command().args(["sync", "calendar"]).assert().success();
    let canonical = env.data_dir.join(format!("plans/next/{HABIT}.ics"));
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
    let text = format!(
        "[ ] Review @2026-11-09T09:15 R:FREQ=DAILY #{HELD}\n[ ] Other @2026-11-10T09:15 R:FREQ=DAILY #{OTHER}\n"
    );
    env.write_actions("next.habits.actions", &text);
    let resource = "plans/next/peer-resource.ics";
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
    env.write_text(resource, &peer);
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
    assert!(!env.data_dir.join(format!("plans/next/{HELD}.ics")).exists());
    assert!(
        env.data_dir
            .join(format!("plans/next/{OTHER}.ics"))
            .exists()
    );
}

#[test]
fn floating_and_utc_anchors_keep_their_value_forms() {
    for (offset, suffix) in [("", ""), ("+00:00", "Z")] {
        const HABIT: &str = "01951111-0000-7000-8000-000000000031";
        let env = TestEnv::new();
        env.write_actions(
            "next.habits.actions",
            &format!("[ ] Review @2026-11-09T09:15{offset} R:FREQ=DAILY #{HABIT}\n"),
        );
        env.command().args(["sync", "calendar"]).assert().success();
        let event =
            fs::read_to_string(env.data_dir.join(format!("plans/next/{HABIT}.ics"))).unwrap();
        assert!(
            event
                .lines()
                .any(|line| line == format!("DTSTART:20261109T091500{suffix}")),
            "{event}"
        );
        assert!(!event.contains("VTIMEZONE"), "{event}");
    }
}
