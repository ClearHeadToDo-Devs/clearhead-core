mod common;
use chrono::{Local, TimeZone};
use common::{ROOT_ID, TestEnv, charter_id, snapshot_tree};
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

/// A daily recurring VEVENT whose first slot arrived a minute ago, written
/// straight into the plans vdir the way a calendar client would leave it.
fn daily_series_ics(uid: &str, summary: &str, description: Option<&str>) -> String {
    let anchor = (chrono::Utc::now() - chrono::Duration::minutes(1)).format("%Y%m%dT%H%M%SZ");
    let description = description
        .map(|text| format!("DESCRIPTION:{text}\r\n"))
        .unwrap_or_default();
    format!(
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:VEVENT\r\nUID:{uid}\r\nDTSTAMP:{anchor}\r\n{description}DTSTART:{anchor}\r\nRRULE:FREQ=DAILY\r\nSUMMARY:{summary}\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
    )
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

    // A new charter's document declares a minted id, which names its collection.
    let dogfood_id = document
        .lines()
        .find_map(|line| line.strip_prefix("id: "))
        .expect("add charter declares an id");
    let series = env.work_dir.join(format!(
        ".clearhead/plans/{dogfood_id}/019f0000-0000-7000-8000-0000000000d1.ics"
    ));
    fs::create_dir_all(series.parent().unwrap()).unwrap();
    fs::write(
        &series,
        daily_series_ics(
            "019f0000-0000-7000-8000-0000000000d1",
            "Dogfood recurring check",
            None,
        ),
    )
    .unwrap();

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
    env.declare("review");
    env.write_actions("review.actions", "");
    env.write_text(
        &format!(
            "plans/{}/019f0000-0000-7000-8000-0000000000d2.ics",
            charter_id("review")
        ),
        &daily_series_ics(
            "019f0000-0000-7000-8000-0000000000d2",
            "Recurring review",
            Some("template: named"),
        ),
    );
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
    env.declare("work");
    env.write_actions(
        "work.actions",
        "[ ] Still here @2026-06-01 #019baaec-00b6-7991-be34-94b6821261ef\n",
    );
    let actions_path = env.data_dir.join("charters/inbox.actions");
    let resource = env.plans("inbox").join(format!("{uuid}.ics"));
    env.declare("inbox");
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
    env.declare("inbox");
    env.write_actions("inbox.actions", "");
    let resource = env.plans("inbox").join("client-resource.ics");
    env.write_text(
        &format!("plans/{}/client-resource.ics", charter_id("inbox")),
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
    env.declare("inbox");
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
        .join(charter_id("inbox"))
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
    env.declare("inbox");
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
        &format!("plans/{}/{}.ics", charter_id("inbox"), uuid),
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
    env.declare("inbox");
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
        .join(charter_id("inbox"))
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
    env.declare("inbox");
    env.write_actions("inbox.actions", "");
    let uid = "calendar-client-generated@example.test";
    env.write_text(
        &format!("plans/{}/client-resource.ics", charter_id("inbox")),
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
    let original_resource = env.plans("inbox").join("client-resource.ics");
    let resource = fs::read_to_string(&original_resource).unwrap();
    assert!(resource.contains(&format!("UID:{}", uid)));

    // Deleting the collection's only resource unschedules and unlinks the
    // Action; a different collection still holds an event.
    env.declare("work");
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
            .join(format!("plans/{}/{adopted_id}.ics", charter_id("inbox")))
            .exists()
    );
    let actions = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    assert!(actions.contains("[-] Captured in calendar"));
    assert!(!actions.contains("@2026-05-01"), "{actions}");
    assert!(!actions.contains(":2026-05-01"), "{actions}");
}

#[test]
fn test_sync_calendar_routes_the_root_collection_to_root_not_nested_primary_file() {
    let env = TestEnv::new();
    env.declare_root();
    env.write_actions(
        "next.actions",
        "[ ] Root sentinel #019baaec-00b6-7991-be34-94b6821261a0",
    );
    env.write_actions(
        "linux/next.actions",
        "[ ] Nested sentinel #019baaec-00b6-7991-be34-94b6821261a1",
    );
    env.write_text(
        &format!("plans/{ROOT_ID}/client-resource.ics"),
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
    env.declare("work");
    env.write_actions(
        "work.actions",
        "[ ] Still here @2026-06-01 #019baaec-00b6-7991-be34-94b6821261ef\n",
    );
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.declare("inbox");
    env.write_actions(
        "inbox.actions",
        &format!(
            "[-] Keep the action @2026-04-28T10:00 :2026-04-29T17:00 !7 +work #{}",
            uuid
        ),
    );
    env.command().arg("sync").arg("calendar").assert().success();
    let resource = env.plans("inbox").join(format!("{}.ics", uuid));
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
    env.declare("inbox");
    env.write_actions(
        "inbox.actions",
        &format!(
            "[ ] Cancel from calendar @2026-04-20T10:00:00+00:00 #{}",
            uuid
        ),
    );
    env.command().arg("sync").arg("calendar").assert().success();
    env.write_text(
        &format!("plans/{}/{}.ics", charter_id("inbox"), uuid),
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
    env.declare("inbox");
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
        &format!("plans/{}/{}.ics", charter_id("inbox"), uuid),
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
    env.declare("inbox");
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
        &format!("plans/{}/{}.ics", charter_id("inbox"), uuid),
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
        .join(charter_id("inbox"))
        .join(format!("{}.ics", uuid));
    let plans = clearhead_core::workspace::calendar::ics::parse_ics(
        &fs::read_to_string(&ics_path).unwrap(),
        &ics_path,
    )
    .unwrap();
    assert_eq!(plans.len(), 1);
    assert_eq!(plans[0].plan.external_id.as_deref(), Some(uuid));
    let dt = plans[0].plan.dtstart.unwrap();
    assert_eq!(dt.format("%Y-%m-%dT%H:%M").to_string(), "2026-04-29T10:00");
}

#[test]
fn test_sync_calendar_conflict_can_be_resolved_toward_calendar() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.declare("inbox");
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
        &format!("plans/{}/{}.ics", charter_id("inbox"), uuid),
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
    env.declare("inbox");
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
            &format!("plans/{}/{uid}.ics", charter_id("inbox")),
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
fn test_sync_calendar_conflict_can_be_resolved_for_one_action_by_its_alias() {
    let env = TestEnv::new();
    let chosen = "019baaec-00b6-7991-be34-94b68212619a";
    let other = "019bffff-0000-7000-8000-000000000001";
    env.declare("inbox");
    env.write_actions(
        "inbox.actions",
        &format!(
            "[ ] Chosen =dentist @2026-04-29T10:00 #{chosen}\n[ ] Other =other @2026-04-29T10:00 #{other}"
        ),
    );
    let base = Local
        .with_ymd_and_hms(2026, 4, 28, 10, 0, 0)
        .unwrap()
        .to_rfc3339();
    write_plans_sync_store_for(&env, &[chosen, other], &base);
    for (uid, title) in [(chosen, "Chosen"), (other, "Other")] {
        env.write_text(
            &format!("plans/{}/{uid}.ics", charter_id("inbox")),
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
            "dentist",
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

#[test]
fn a_charter_whose_document_declares_no_id_has_no_calendar_and_sync_says_so() {
    let env = TestEnv::new();
    env.write_actions(
        "loose.actions",
        "[ ] Dentist @2026-04-28T10:00 #019baaec-00b6-7991-be34-94b6821261b1\n",
    );
    env.write_actions(
        "loose.habits.actions",
        "[=] Stretch @2026-04-28 R:FREQ=DAILY #019baaec-00b6-7991-be34-94b6821261b2\n",
    );

    env.command()
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stderr(predicate::str::contains(
            "charter 'loose' declares no id in its document, so it has no calendar collection",
        ))
        .stderr(predicate::str::contains(
            "Habit 'Stretch' not exported: its charter's document declares no id",
        ));
    assert!(!env.data_dir.join("plans").exists());
}
