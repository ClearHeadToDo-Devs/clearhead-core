mod common;
use chrono::{Local, TimeZone};
use common::{TestEnv, snapshot_tree};
use predicates::prelude::*;
use std::fs;

fn write_plans_sync_store(env: &TestEnv, action_id: &str, scheduled_at: &str) {
    write_plans_sync_store_for(env, &[action_id], scheduled_at);
}

/// Record `scheduled_at` as the last-agreed base for every action in `action_ids`.
fn write_plans_sync_store_for(env: &TestEnv, action_ids: &[&str], scheduled_at: &str) {
    let actions: serde_json::Map<_, _> = action_ids
        .iter()
        .map(|id| {
            (
                id.to_string(),
                serde_json::json!({ "scheduled_at": scheduled_at }),
            )
        })
        .collect();
    let content = serde_json::json!({
        "version": 1,
        "plans_root": env.data_dir.join("plans"),
        "actions": actions
    });
    env.write_text(
        "sync/plans.json",
        &serde_json::to_string_pretty(&content).unwrap(),
    );
}

#[test]
fn fresh_init_charter_calendar_sync_stamps_into_the_real_charter() {
    let env = TestEnv::new();

    env.command().arg("init").assert().success();
    assert!(
        env.work_dir
            .join(".clearhead/charters/next.actions")
            .exists(),
        "init must materialize the project root charter"
    );
    assert!(
        env.work_dir.join(".clearhead/charters/.next.json").exists(),
        "the root charter must have persistent identity"
    );

    env.command()
        .args(["add", "charter", "Dogfood Operations", "--alias", "dogfood"])
        .assert()
        .success();
    // Every live charter names an objective (specifications/objectives.md);
    // the CLI has no flag for it yet, so link the root objective init wrote.
    let dogfood = env.work_dir.join(".clearhead/charters/dogfood.md");
    let document = fs::read_to_string(&dogfood).unwrap();
    fs::write(
        &dogfood,
        document.replacen(
            "alias: dogfood\n",
            "alias: dogfood\nobjectives: [work]\n",
            1,
        ),
    )
    .unwrap();

    let anchor = (Local::now() - chrono::Duration::minutes(1)).to_rfc3339();
    env.command()
        .args([
            "add",
            "plan",
            "Dogfood recurring check",
            "--charter",
            "dogfood",
            "--scheduled-at",
            &anchor,
            "--rrule",
            "FREQ=DAILY",
        ])
        .assert()
        .success();

    // The recurring event becomes a Habit; catch-up stamps its arrived slot.
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "new habit: Dogfood recurring check",
        ));
    env.command().args(["apply", "habits"]).assert().success();

    let actions =
        fs::read_to_string(env.work_dir.join(".clearhead/charters/dogfood.actions")).unwrap();
    assert!(actions.contains("Dogfood recurring check"), "{actions}");

    // A fresh charter — and the project root `init` just wrote — starts New
    // (specifications/charters.md), which hides open Actions from engagement
    // and from `doctor`'s clean bill of health; activate both before
    // asserting the workspace is clean.
    env.command()
        .args(["update", "charter", "work", "--state", "active"])
        .assert()
        .success();
    env.command()
        .args(["update", "charter", "dogfood", "--state", "active"])
        .assert()
        .success();

    env.command()
        .arg("doctor")
        .assert()
        .success()
        .stdout(predicate::str::contains("workspace clean"));
}

#[test]
fn a_calendar_series_with_an_invalid_template_generates_nothing_until_fixed() {
    let env = TestEnv::new();
    env.write_actions("review.actions", "");
    let anchor = (Local::now() - chrono::Duration::minutes(1)).to_rfc3339();
    env.command()
        .args([
            "add",
            "plan",
            "Recurring review",
            "--charter",
            "review",
            "--scheduled-at",
            &anchor,
            "--rrule",
            "FREQ=DAILY",
            "--template",
            "named",
        ])
        .assert()
        .success();
    env.command().args(["sync", "calendar"]).assert().success();
    let template = "templates/named.actions";
    for (code, child) in [("E002", "@2026-11-05 R:FREQ=DAILY"), ("E009", "<scaffold")] {
        env.write_text(
            template,
            &format!("[ ] Review =scaffold\n  >[ ] Invalid step {child}\n"),
        );
        let before = snapshot_tree(&env.data_dir);
        env.command()
            .args(["apply", "habits"])
            .assert()
            .failure()
            .stderr(predicate::str::contains("templates/named.actions:2"))
            .stderr(predicate::str::contains(code));
        assert_eq!(snapshot_tree(&env.data_dir), before);
    }

    // Habit template steps keep written ids (process.md, Habits).
    env.write_text(
        template,
        "[ ] Valid step #019f0000-0000-7000-8000-0000000000aa\n",
    );
    env.command().args(["apply", "habits"]).assert().success();
    let actions = fs::read_to_string(env.data_dir.join("charters/review.actions")).unwrap();
    assert!(actions.contains("Valid step"), "{actions}");
}

#[test]
fn sync_calendar_refuses_a_quarantined_action_workspace() {
    let env = TestEnv::new();
    let malformed = concat!(
        "[ ] Read [[docs|https://example.com\n",
        "[ ] Next #019f0000-0000-7000-8000-000000000001\n",
    );
    env.write_text("charters/inbox.actions", malformed);

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("sync calendar refused"));
    assert_eq!(
        fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap(),
        malformed,
        "semantic mutation refusal must leave source byte-stable"
    );
}

#[test]
fn test_read_plans_shows_recurring_vtodo() {
    let env = TestEnv::new();
    env.write_plan_ics("inbox", "root.ics", &["My Plan"]);
    env.command()
        .arg("read")
        .arg("plans")
        .assert()
        .success()
        .stdout(predicate::str::contains("BEGIN:VCALENDAR"))
        .stdout(predicate::str::contains("SUMMARY:My Plan"));
}

#[test]
fn test_read_plans_honors_ids_and_refuses_jsonld_until_recurrence_is_specified() {
    let env = TestEnv::new();
    env.write_plan_ics("inbox", "root.ics", &["My Plan"]);

    let ids = env
        .command()
        .args(["read", "plans", "--format", "ids"])
        .output()
        .unwrap();
    assert!(ids.status.success());
    let ids = String::from_utf8(ids.stdout).unwrap();
    let id = ids.trim();
    assert_eq!(id.len(), 36, "{ids}");
    assert!(uuid::Uuid::parse_str(id).is_ok(), "{ids}");

    // The application graph does not define recurrence yet, so a JSON-LD
    // document would silently lack the plans: the command fails with why and
    // what to use instead.
    let jsonld = env
        .command()
        .args(["read", "plans", "--format", "json-ld"])
        .output()
        .unwrap();
    assert!(!jsonld.status.success());
    assert!(jsonld.stdout.is_empty());
    let stderr = String::from_utf8_lossy(&jsonld.stderr);
    assert!(stderr.contains("does not define recurrence"), "{stderr}");
    assert!(stderr.contains("--format json"), "{stderr}");
}

#[test]
fn test_import_plans_converts_multi_vtodo_ics_to_configured_vdir_files() {
    let env = TestEnv::new();
    env.write_actions("bulk-export.actions", "");
    let source = env.data_dir.join("bulk-export.ics");
    fs::write(
        &source,
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:plan-one@example.com\r\nSUMMARY:Plan One\r\nDTSTART:20260428T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nBEGIN:VTODO\r\nUID:plan-two@example.com\r\nSUMMARY:Plan Two\r\nDTSTART:20260429T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
    ).unwrap();
    env.command()
        .arg("import")
        .arg("plans")
        .arg(&source)
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "Imported 2 plan(s) into charter 'bulk-export'",
        ));
    let plans_dir = env.data_dir.join("plans").join("bulk-export");
    let first = fs::read_to_string(plans_dir.join("plan-one@example.com.ics")).unwrap();
    assert!(first.contains("BEGIN:VEVENT"), "{first}");
    assert!(!first.contains("BEGIN:VTODO"), "{first}");
    assert!(first.contains("RRULE:FREQ=WEEKLY"), "{first}");
    assert!(plans_dir.join("plan-two@example.com.ics").exists());
    env.command()
        .arg("read")
        .arg("plans")
        .assert()
        .success()
        .stdout(predicate::str::contains("Plan One"));
}

#[test]
fn test_import_plans_honors_explicit_charter_flag() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "");
    let source = env.data_dir.join("calendar.ics");
    fs::write(
        &source,
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:focus@example.com\r\nSUMMARY:Focus Block\r\nDTSTART:20260428T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
    ).unwrap();
    env.command()
        .arg("import")
        .arg("plans")
        .arg(&source)
        .arg("--charter")
        .arg("inbox")
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "Imported 1 plan(s) into charter 'inbox'",
        ));
    assert!(
        env.data_dir
            .join("plans")
            .join("inbox")
            .join("focus@example.com.ics")
            .exists()
    );
}

#[test]
fn test_import_plans_errors_on_existing_uid_without_overwrite() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "");
    let existing = env
        .data_dir
        .join("plans")
        .join("inbox")
        .join("focus@example.com.ics");
    fs::create_dir_all(existing.parent().unwrap()).unwrap();
    fs::write(&existing, "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:focus@example.com\r\nSUMMARY:Old Focus\r\nDTSTART:20260427T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n").unwrap();
    let source = env.data_dir.join("collision.ics");
    fs::write(&source, "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:focus@example.com\r\nSUMMARY:New Focus\r\nDTSTART:20260428T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n").unwrap();
    env.command()
        .arg("import")
        .arg("plans")
        .arg(&source)
        .arg("--charter")
        .arg("inbox")
        .assert()
        .failure()
        .stderr(predicate::str::contains("re-run with --overwrite"));
    assert!(
        fs::read_to_string(existing)
            .unwrap()
            .contains("SUMMARY:Old Focus")
    );
}

#[test]
fn test_import_plans_overwrites_existing_uid_with_flag() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "");
    let existing = env
        .data_dir
        .join("plans")
        .join("inbox")
        .join("focus@example.com.ics");
    fs::create_dir_all(existing.parent().unwrap()).unwrap();
    fs::write(&existing, "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:focus@example.com\r\nSUMMARY:Old Focus\r\nDTSTART:20260427T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n").unwrap();
    let source = env.data_dir.join("collision.ics");
    fs::write(&source, "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:focus@example.com\r\nSUMMARY:New Focus\r\nDTSTART:20260428T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\nEND:VCALENDAR\r\n").unwrap();
    env.command()
        .arg("import")
        .arg("plans")
        .arg(&source)
        .arg("--charter")
        .arg("inbox")
        .arg("--overwrite")
        .assert()
        .success()
        .stdout(predicate::str::contains("(1 overwritten)"));
    let content = fs::read_to_string(existing).unwrap();
    assert!(content.contains("SUMMARY:New Focus"), "{content}");
    assert!(content.contains("BEGIN:VEVENT"), "{content}");
    assert!(!content.contains("BEGIN:VTODO"), "{content}");
}

#[test]
fn test_error_on_missing_ics_file() {
    let env = TestEnv::new();
    env.command()
        .arg("read")
        .arg("plans")
        .arg("--file")
        .arg("/nonexistent/path.ics")
        .assert()
        .failure();
}

#[test]
fn test_add_command_with_options() {
    let env = TestEnv::new();
    env.write_actions("next.actions", "");
    env.command()
        .arg("add")
        .arg("plan")
        .arg("High Priority Task")
        .arg("--priority")
        .arg("1")
        .arg("--context")
        .arg("work")
        .arg("--context")
        .arg("urgent")
        .arg("--description")
        .arg("Do it now")
        .arg("--rrule")
        .arg("FREQ=WEEKLY;BYDAY=MO")
        .assert()
        .success();
    let plans_dir = env.data_dir.join("plans").join("next");
    let written = fs::read_dir(&plans_dir)
        .unwrap()
        .next()
        .unwrap()
        .unwrap()
        .path();
    let content = fs::read_to_string(written).unwrap();
    assert!(content.contains("SUMMARY:High Priority Task"));
    assert!(content.contains("DESCRIPTION:Do it now"));
    assert!(content.contains("RRULE:FREQ=WEEKLY;BYDAY=MO"));
}

#[test]
fn test_add_plan_file_flag_writes_configured_event_to_explicit_path() {
    let env = TestEnv::new();
    let output = env
        .data_dir
        .join("plans")
        .join("focus")
        .join("focus-block.ics");
    env.command()
        .arg("add")
        .arg("plan")
        .arg("Focus Block")
        .arg("--file")
        .arg(&output)
        .arg("--rrule")
        .arg("FREQ=WEEKLY;BYDAY=TU")
        .arg("--scheduled-at")
        .arg("2026-04-28T10:00:00Z")
        .assert()
        .success();
    let content = fs::read_to_string(&output).unwrap();
    assert!(content.contains("SUMMARY:Focus Block"));
    assert!(content.contains("BEGIN:VEVENT"));
    assert!(!content.contains("BEGIN:VTODO"));
}

#[test]
fn test_add_plan_file_flag_rejects_non_ics_path() {
    let env = TestEnv::new();
    env.command()
        .arg("add")
        .arg("plan")
        .arg("Focus Block")
        .arg("--file")
        .arg(env.data_dir.join("plans").join("focus"))
        .arg("--rrule")
        .arg("FREQ=WEEKLY;BYDAY=TU")
        .assert()
        .failure()
        .stderr(predicate::str::contains("must end with '.ics'"));
}

#[test]
fn test_complete_plan_explains_state_lives_on_acts() {
    let env = TestEnv::new();
    env.write_ics("inbox/plans/scheduled-plan.ics", &["Scheduled Plan"]);
    env.command()
        .arg("complete")
        .arg("plan")
        .arg("Scheduled Plan")
        .assert()
        .failure()
        .stderr(predicate::str::contains("use `complete action`"));
}

#[test]
fn test_archive_plans_explains_externally_owned_schedule_lifecycle() {
    let env = TestEnv::new();
    env.command()
        .arg("archive")
        .arg("plans")
        .assert()
        .failure()
        .stderr(predicate::str::contains("use `delete plan`"));
}

#[test]
fn test_sync_events_command() {
    let env = TestEnv::new();
    let uuid1 = "019baaec-00b6-7991-be34-94b68212619a";
    let uuid2 = "019baaec-00b6-7991-be34-94b68212619b";
    env.write_actions(
        "next.actions",
        &format!("[ ] Task 1 #{}\n[ ] Task 2 #{}", uuid1, uuid2),
    );
    env.command()
        .arg("sync")
        .arg("events")
        .assert()
        .success()
        .stdout(predicate::str::contains("2 events backfilled"));
    env.command().arg("sync").arg("events").assert().success();
    let uuid3 = "019baaec-00b6-7991-be34-94b68212619c";
    env.write_actions(
        "next.actions",
        &format!(
            "[ ] Task 1 #{}\n[ ] Task 2 #{}\n[ ] Task 3 #{}",
            uuid1, uuid2, uuid3
        ),
    );
    env.command().arg("sync").arg("events").assert().success();
}

#[test]
fn test_sync_calendar_dry_run_matches_vevent_creation_and_unlink_lifecycle_without_writes() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b6821261e1";
    // Deleting inbox's only event is a deletion while work remains populated.
    env.write_actions(
        "work.actions",
        "[ ] Still here @2026-06-01 #019baaec-00b6-7991-be34-94b6821261ef\n",
    );
    let actions_path = env.data_dir.join("charters/inbox.actions");
    let resource = env.data_dir.join(format!("plans/inbox/{uuid}.ics"));
    env.write_actions(
        "inbox.actions",
        &format!("[ ] Focus @2026-04-28T10:00 :2026-04-28T11:00 #{uuid}"),
    );

    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success()
        .stdout(predicate::str::contains("push action → calendar"))
        .stdout(predicate::str::contains(
            "Dry run complete. 2 push, 0 pull, 0 converged, 0 conflict.",
        ));
    assert_eq!(snapshot_tree(&env.data_dir), before);
    assert!(!resource.exists());

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "Sync complete. 2 push, 0 pull, 0 converged, 0 conflict.",
        ));
    assert!(
        fs::read_to_string(&resource)
            .unwrap()
            .contains("BEGIN:VEVENT")
    );

    fs::remove_file(&resource).unwrap();
    let before_delete = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "pull calendar → action unscheduled",
        ))
        .stdout(predicate::str::contains(
            "Dry run complete. 0 push, 1 pull, 0 converged, 0 conflict.",
        ));
    assert_eq!(snapshot_tree(&env.data_dir), before_delete);
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "Sync complete. 0 push, 1 pull, 0 converged, 0 conflict.",
        ));
    let unscheduled = fs::read_to_string(&actions_path).unwrap();
    assert!(!unscheduled.contains("@2026-04-28"), "{unscheduled}");

    fs::write(
        &actions_path,
        format!("[ ] Focus @2026-04-29T10:00 :2026-04-29T11:00 #{uuid}\n"),
    )
    .unwrap();
    env.command().args(["sync", "calendar"]).assert().success();
    fs::write(&actions_path, format!("[ ] Focus #{uuid}\n")).unwrap();
    let before_clear = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "push action → calendar Plan removed",
        ))
        .stdout(predicate::str::contains(
            "Dry run complete. 1 push, 0 pull, 0 converged, 0 conflict.",
        ));
    assert_eq!(snapshot_tree(&env.data_dir), before_clear);
    assert!(resource.exists());
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "Sync complete. 1 push, 0 pull, 0 converged, 0 conflict.",
        ));
    assert!(!resource.exists());
}

#[test]
fn test_sync_calendar_dry_run_matches_vtodo_adoption_without_writes() {
    let env = TestEnv::new();
    env.write_config(r#"{"plan_component":"vtodo"}"#);
    env.write_actions("inbox.actions", "");
    let resource = env.data_dir.join("plans/inbox/client-resource.ics");
    env.write_text(
        "plans/inbox/client-resource.ics",
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:foreign-dry-run@example.test\r\nSUMMARY:Peer task\r\nDESCRIPTION:Peer detail\r\nDTSTART:20260420T100000Z\r\nDUE:20260420T110000Z\r\nSTATUS:IN-PROCESS\r\nPRIORITY:3\r\nCATEGORIES:home,phone\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
    );

    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar", "--dry-run"])
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → new action"))
        .stdout(predicate::str::contains(
            "Dry run complete. 0 push, 1 pull, 0 converged, 0 conflict.",
        ));
    assert_eq!(snapshot_tree(&env.data_dir), before);

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → new action"))
        .stdout(predicate::str::contains(
            "Sync complete. 0 push, 1 pull, 0 converged, 0 conflict.",
        ));
    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    let adopted = clearhead_core::parse_actions(&actions).unwrap();
    assert_eq!(adopted.len(), 1);
    assert_eq!(adopted[0].id.get_version_num(), 7);
    assert_eq!(
        adopted[0].state,
        clearhead_core::domain::ActionState::InProgress
    );
    assert!(
        fs::read_to_string(resource)
            .unwrap()
            .contains("UID:foreign-dry-run@example.test")
    );
}

#[test]
fn test_sync_calendar_creates_action_mirror_and_stamps_sync_store() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!("[ ] Sync me @2026-04-28T10:00 #{}", uuid),
    );

    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("push action → calendar"))
        .stdout(predicate::str::contains(
            "Sync complete. 1 push, 0 pull, 0 converged, 0 conflict.",
        ));

    let ics_path = env
        .data_dir
        .join("plans")
        .join("inbox")
        .join(format!("{}.ics", uuid));
    let ics = fs::read_to_string(&ics_path).unwrap();
    assert!(ics.contains(&format!("UID:{}", uuid)));
    assert!(ics.contains("SUMMARY:Sync me"));

    let sync_store = fs::read_to_string(env.data_dir.join("sync").join("plans.json")).unwrap();
    assert!(sync_store.contains("scheduled_at"));
    assert!(sync_store.contains(uuid));
}

#[test]
fn test_sync_calendar_pulls_calendar_edit_into_action_file() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!("[ ] Pull me @2026-04-28T10:00 #{}", uuid),
    );

    let base = Local
        .with_ymd_and_hms(2026, 4, 28, 10, 0, 0)
        .unwrap()
        .to_rfc3339();
    write_plans_sync_store(&env, uuid, &base);
    env.write_text(
        &format!("plans/inbox/{}.ics", uuid),
        &format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:{}\r\nSUMMARY:Pull me\r\nSTATUS:NEEDS-ACTION\r\nDTSTART:20260429T100000\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            uuid
        ),
    );

    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → action"))
        .stdout(predicate::str::contains(
            "Sync complete. 0 push, 1 pull, 0 converged, 0 conflict.",
        ));

    let actions = fs::read_to_string(env.data_dir.join("charters").join("inbox.actions")).unwrap();
    assert!(actions.contains("@2026-04-29T10:00"));

    let sync_store = fs::read_to_string(env.data_dir.join("sync").join("plans.json")).unwrap();
    assert!(sync_store.contains("scheduled_at"));
    assert!(sync_store.contains("2026-04-29T10:00:00"));
}

#[test]
fn test_sync_calendar_pulls_all_owned_vtodo_fields_from_arbitrary_vdir_filename() {
    let env = TestEnv::new();
    env.write_config(r#"{"plan_component":"vtodo"}"#);
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!(
            "[ ] Original $ old notes $ @2026-04-28T10:00 :2026-04-29T17:00 #{}",
            uuid
        ),
    );
    env.command().arg("sync").arg("calendar").assert().success();

    let canonical = env
        .data_dir
        .join("plans")
        .join("inbox")
        .join(format!("{}.ics", uuid));
    let transported = canonical.parent().unwrap().join("server-resource-name.ics");
    fs::rename(&canonical, &transported).unwrap();
    fs::write(
        &transported,
        format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Other Client//EN\r\nBEGIN:VTODO\r\nUID:{}\r\nSUMMARY:Edited title\r\nDESCRIPTION:edited notes\r\nSTATUS:COMPLETED\r\nPRIORITY:9\r\nCATEGORIES:calendar,portable\r\nDTSTART:20260430T140000Z\r\nDUE:20260501T180000Z\r\nCOMPLETED:20260430T150000Z\r\nX-CLIENT-METADATA:keep-me\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            uuid
        ),
    )
    .unwrap();

    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → action"));

    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    assert!(actions.contains("[x] Edited title"));
    assert!(actions.contains("edited notes"), "{actions}");
    assert!(actions.contains("%2026-04-30T"));
    assert!(actions.contains("!9"), "{actions}");
    assert!(actions.contains("+calendar,portable"), "{actions}");
    assert!(
        !canonical.exists(),
        "sync must not duplicate a transport-renamed resource"
    );
    let resource = fs::read_to_string(transported).unwrap();
    assert!(resource.contains("X-CLIENT-METADATA:keep-me"));
}

#[test]
fn test_sync_calendar_imports_calendar_created_vtodo_with_arbitrary_uid() {
    let env = TestEnv::new();
    env.write_config(r#"{"plan_component":"vtodo"}"#);
    env.write_actions("inbox.actions", "");
    let uid = "calendar-client-generated@example.test";
    env.write_text(
        "plans/inbox/client-resource.ics",
        &format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Calendar Client//EN\r\nBEGIN:VTODO\r\nUID:{}\r\nSUMMARY:Captured in calendar\r\nDESCRIPTION:created from the calendar UI\r\nSTATUS:IN-PROCESS\r\nPRIORITY:8\r\nCATEGORIES:errands,phone\r\nDTSTART:20260501T170000Z\r\nDUE:20260501T180000Z\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            uid
        ),
    );

    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → new action"));

    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    assert!(actions.contains("[-] Captured in calendar"), "{actions}");
    assert!(actions.contains("!8"), "{actions}");
    assert!(actions.contains("+errands,phone"), "{actions}");
    let adopted = clearhead_core::parse_actions(&actions).unwrap();
    assert_eq!(adopted.len(), 1);
    let adopted_id = adopted[0].id;
    assert_eq!(adopted_id.get_version_num(), 7);

    // Adoption is stable and does not rewrite the client's interoperable UID
    // or transport-selected resource path.
    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("Already in sync."));
    let original_resource = env.data_dir.join("plans/inbox/client-resource.ics");
    let resource = fs::read_to_string(&original_resource).unwrap();
    assert!(resource.contains(&format!("UID:{}", uid)));

    // Deleting the collection's only resource unschedules and unlinks the
    // Action; a different collection still holds an event.
    env.write_actions(
        "work.actions",
        "[ ] Still here @2026-06-01 #019baaec-00b6-7991-be34-94b6821261ef\n",
    );
    env.command().arg("sync").arg("calendar").assert().success();
    fs::remove_file(&original_resource).unwrap();
    env.command().arg("sync").arg("calendar").assert().success();
    assert!(!original_resource.exists());
    assert!(
        !env.data_dir
            .join(format!("plans/inbox/{adopted_id}.ics"))
            .exists()
    );
    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    assert!(actions.contains("[-] Captured in calendar"));
    assert!(!actions.contains("@2026-05-01"), "{actions}");
    assert!(!actions.contains(":2026-05-01"), "{actions}");
}

#[test]
fn test_sync_calendar_routes_next_collection_to_root_not_nested_primary_file() {
    let env = TestEnv::new();
    env.write_actions(
        "next.actions",
        "[ ] Root sentinel #019baaec-00b6-7991-be34-94b6821261a0",
    );
    env.write_actions(
        "linux/next.actions",
        "[ ] Nested sentinel #019baaec-00b6-7991-be34-94b6821261a1",
    );
    env.write_text(
        "plans/next/client-resource.ics",
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Calendar Client//EN\r\nBEGIN:VTODO\r\nUID:root-capture@example.test\r\nSUMMARY:Captured in root collection\r\nDTSTART:20260501T170000Z\r\nSTATUS:NEEDS-ACTION\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
    );

    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → new action"));

    let root = fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap();
    let nested = fs::read_to_string(env.data_dir.join("charters/linux/next.actions")).unwrap();
    assert!(root.contains("Captured in root collection"), "{root}");
    assert!(!nested.contains("Captured in root collection"), "{nested}");

    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("Already in sync."));
}

#[test]
fn test_sync_calendar_refuses_to_invent_a_charter_for_an_unowned_collection() {
    let env = TestEnv::new();
    env.write_text(
        "plans/fresh/client.ics",
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:fresh-task@example.test\r\nSUMMARY:Fresh capture\r\nDTSTART:20260501T170000Z\r\nSTATUS:NEEDS-ACTION\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
    );
    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .failure()
        .stderr(predicate::str::contains("has no owning charter"));
    assert!(!env.data_dir.join("charters/fresh.actions").exists());
}

#[test]
fn test_sync_calendar_deletion_unschedules_without_recreating_projection() {
    let env = TestEnv::new();
    env.write_actions(
        "work.actions",
        "[ ] Still here @2026-06-01 #019baaec-00b6-7991-be34-94b6821261ef\n",
    );
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!(
            "[-] Keep the action @2026-04-28T10:00 :2026-04-29T17:00 !7 +work #{}",
            uuid
        ),
    );
    env.command().arg("sync").arg("calendar").assert().success();
    let resource = env.data_dir.join(format!("plans/inbox/{}.ics", uuid));
    fs::remove_file(&resource).unwrap();

    env.command().arg("sync").arg("calendar").assert().success();
    assert!(!resource.exists());
    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    assert!(actions.contains("[-] Keep the action"));
    assert!(actions.contains("!7"), "{actions}");
    assert!(actions.contains("+work"), "{actions}");
    assert!(!actions.contains("@2026-04-28"), "{actions}");
    assert!(
        actions.contains(":2026-04-29T17:00"),
        "the window is not calendar data: {actions}"
    );
}

#[test]
fn test_sync_calendar_status_cancelled_is_the_explicit_cancellation_signal() {
    let env = TestEnv::new();
    env.write_config(r#"{"plan_component":"vtodo"}"#);
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!(
            "[ ] Cancel from calendar @2026-04-20T10:00:00+00:00 #{}",
            uuid
        ),
    );
    env.command().arg("sync").arg("calendar").assert().success();
    env.write_text(
        &format!("plans/inbox/{}.ics", uuid),
        &format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VTODO\r\nUID:{}\r\nSUMMARY:Cancel from calendar\r\nDTSTART:20260420T100000Z\r\nSTATUS:CANCELLED\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            uuid
        ),
    );

    env.command()
        .arg("sync")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → action"));
    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    assert!(actions.contains("[_] Cancel from calendar"), "{actions}");
}

#[test]
fn test_sync_calendar_exits_2_while_a_conflict_is_unresolved() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!("[ ] Clash @2026-04-29T10:00 #{}", uuid),
    );
    let base = Local
        .with_ymd_and_hms(2026, 4, 28, 10, 0, 0)
        .unwrap()
        .to_rfc3339();
    write_plans_sync_store(&env, uuid, &base);
    env.write_text(
        &format!("plans/inbox/{}.ics", uuid),
        &format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:{}\r\nSUMMARY:Clash\r\nSTATUS:NEEDS-ACTION\r\nDTSTART:20260430T100000\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            uuid
        ),
    );

    for dry_run in [true, false] {
        let mut command = env.command();
        command.arg("sync").arg("calendar");
        if dry_run {
            command.arg("--dry-run");
        }
        command
            .assert()
            .code(2)
            .stdout(predicate::str::contains("1 conflict."))
            .stderr(predicate::str::contains("1 conflict(s) left unresolved"));
    }

    env.command()
        .arg("sync")
        .arg("calendar")
        .arg("--conflict")
        .arg("action")
        .assert()
        .success();
}

#[test]
fn test_sync_calendar_conflict_can_be_resolved_toward_action() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!("[ ] Clash @2026-04-29T10:00 #{}", uuid),
    );

    let base = Local
        .with_ymd_and_hms(2026, 4, 28, 10, 0, 0)
        .unwrap()
        .to_rfc3339();
    write_plans_sync_store(&env, uuid, &base);
    env.write_text(
        &format!("plans/inbox/{}.ics", uuid),
        &format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:{}\r\nSUMMARY:Clash\r\nSTATUS:NEEDS-ACTION\r\nDTSTART:20260430T100000\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            uuid
        ),
    );

    env.command()
        .arg("sync")
        .arg("calendar")
        .arg("--conflict")
        .arg("action")
        .assert()
        .success()
        .stdout(predicate::str::contains("push action → calendar"))
        .stdout(predicate::str::contains(
            "Sync complete. 1 push, 0 pull, 0 converged, 0 conflict.",
        ));

    let ics_path = env
        .data_dir
        .join("plans")
        .join("inbox")
        .join(format!("{}.ics", uuid));
    let plans = clearhead_cli::filesystem::read_ics_file(&ics_path).unwrap();
    assert_eq!(plans.len(), 1);
    assert_eq!(plans[0].plan.external_id.as_deref(), Some(uuid));
    let dt = plans[0].plan.dtstart.unwrap();
    assert_eq!(dt.format("%Y-%m-%dT%H:%M").to_string(), "2026-04-29T10:00");
}

#[test]
fn test_sync_calendar_conflict_can_be_resolved_toward_calendar() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions(
        "inbox.actions",
        &format!("[ ] Clash @2026-04-29T10:00 #{}", uuid),
    );

    let base = Local
        .with_ymd_and_hms(2026, 4, 28, 10, 0, 0)
        .unwrap()
        .to_rfc3339();
    write_plans_sync_store(&env, uuid, &base);
    env.write_text(
        &format!("plans/inbox/{}.ics", uuid),
        &format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:{}\r\nSUMMARY:Clash\r\nSTATUS:NEEDS-ACTION\r\nDTSTART:20260430T100000\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
            uuid
        ),
    );

    env.command()
        .arg("sync")
        .arg("calendar")
        .arg("--conflict")
        .arg("calendar")
        .assert()
        .success()
        .stdout(predicate::str::contains("pull calendar → action"))
        .stdout(predicate::str::contains(
            "Sync complete. 0 push, 1 pull, 0 converged, 0 conflict.",
        ));

    let actions = fs::read_to_string(env.data_dir.join("charters").join("inbox.actions")).unwrap();
    assert!(actions.contains("@2026-04-30T10:00"));
}

#[test]
fn test_sync_calendar_conflict_can_be_resolved_for_one_action() {
    let env = TestEnv::new();
    let chosen = "019baaec-00b6-7991-be34-94b68212619a";
    let other = "019bffff-0000-7000-8000-000000000001";
    env.write_actions(
        "inbox.actions",
        &format!("[ ] Chosen @2026-04-29T10:00 #{chosen}\n[ ] Other @2026-04-29T10:00 #{other}"),
    );
    let base = Local
        .with_ymd_and_hms(2026, 4, 28, 10, 0, 0)
        .unwrap()
        .to_rfc3339();
    write_plans_sync_store_for(&env, &[chosen, other], &base);
    for (uid, title) in [(chosen, "Chosen"), (other, "Other")] {
        env.write_text(
            &format!("plans/inbox/{uid}.ics"),
            &format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VTODO\r\nUID:{uid}\r\nSUMMARY:{title}\r\nSTATUS:NEEDS-ACTION\r\nDTSTART:20260430T100000\r\nEND:VTODO\r\nEND:VCALENDAR\r\n"
            ),
        );
    }

    env.command()
        .args([
            "sync",
            "calendar",
            "--conflict",
            "calendar",
            "--action",
            "nope",
        ])
        .assert()
        .code(1)
        .stderr(predicate::str::contains(
            "no unresolved calendar conflict matches 'nope'",
        ));

    env.command()
        .args([
            "sync",
            "calendar",
            "--conflict",
            "calendar",
            "--action",
            "#019baa",
        ])
        .assert()
        .code(2)
        .stdout(predicate::str::contains(
            "Sync complete. 0 push, 1 pull, 0 converged, 1 conflict.",
        ));
    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    let line = |title: &str| actions.lines().find(|line| line.contains(title)).unwrap();
    assert!(line("Chosen").contains("@2026-04-30T10:00"), "{actions}");
    assert!(line("Other").contains("@2026-04-29T10:00"), "{actions}");
}

#[test]
fn test_read_plans_rejects_where_flag() {
    let env = TestEnv::new();
    env.command()
        .arg("read")
        .arg("plans")
        .arg("--where")
        .arg("?s a cco:Plan")
        .assert()
        .failure();
}

#[test]
fn test_read_plans_charter_filter() {
    let env = TestEnv::new();
    env.write_actions("build_clearhead.actions", "");
    env.write_plan_ics("build_clearhead", "top-level-plan.ics", &["Top level plan"]);
    env.write_plan_ics("build_clearhead-subcharter", "sub-plan.ics", &["Sub plan"]);
    env.command()
        .arg("read")
        .arg("plans")
        .arg("--charter")
        .arg("build_clearhead")
        .assert()
        .success()
        .stdout(predicate::str::contains("Top level plan"));
}

#[test]
fn test_recursive_requires_charter() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "[ ] Task");
    env.command()
        .arg("read")
        .arg("plans")
        .arg("--recursive")
        .assert()
        .failure();
}

#[test]
fn test_export_plans_stdin_recover_mode_warns_and_succeeds() {
    let env = TestEnv::new();
    env.command()
        .arg("export")
        .arg("plans")
        .arg("-")
        .write_stdin("not valid actions syntax !!!\n[ ] Keep export\n")
        .assert()
        .success()
        .stdout(predicate::str::contains("BEGIN:VCALENDAR"))
        .stderr(predicate::str::contains("parsed with"));
}

#[test]
fn test_sync_events_file_recover_mode_warns_and_succeeds() {
    let env = TestEnv::new();
    env.write_text(
        "charters/recover-sync.actions",
        "not valid actions syntax !!!\n[ ] Sync me #019baaec-00b6-7991-be34-94b68212619a\n",
    );
    let path = env.data_dir.join("charters").join("recover-sync.actions");
    env.command()
        .arg("sync")
        .arg("events")
        .arg(&path)
        .assert()
        .success()
        .stdout(predicate::str::contains("1 events backfilled"))
        .stderr(predicate::str::contains("parsed with"));
}
