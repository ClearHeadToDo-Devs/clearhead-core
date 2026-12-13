use clearhead_cli::filesystem::calendar::{read_plans_sync_store, sync_calendar_with_component};
use clearhead_core::PlanComponentKind;
use clearhead_core::domain::ActionState;
use clearhead_core::workspace::{parse_actions, parse_sidecar};
use uuid::Uuid;

mod common;
use common::{TestEnv, snapshot_tree};
use predicates::str::contains;

fn absent_projection(missing: bool, whole_vdir: bool) {
    for component_kind in [PlanComponentKind::VEvent, PlanComponentKind::VTodo] {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let data = project.join(".clearhead");
        let plans = data.join("plans");
        let actions = data.join("charters/inbox.actions");
        let sidecar = data.join("charters/.inbox.json");
        let id = "019baaec-00b6-7991-be34-94b6821261c0";
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::write(
            &actions,
            format!(
                "[ ] Keep my block @2026-04-20T10:00:00+00:00/2026-04-20T11:00:00+00:00 #{id}\n"
            ),
        )
        .unwrap();
        // A live sibling collection makes deleting inbox's last event a deletion.
        std::fs::write(
            data.join("charters/work.actions"),
            "[ ] Other collection @2026-04-21 #019baaec-00b6-7991-be34-94b6821261cf\n",
        )
        .unwrap();
        sync_calendar_with_component(&project, None, component_kind).unwrap();
        let resource = plans.join(format!("inbox/{id}.ics"));
        let resource_before = std::fs::read(&resource).unwrap();
        let actions_before = std::fs::read(&actions).unwrap();
        let sidecar_before = std::fs::read(&sidecar).unwrap();
        let target = if whole_vdir {
            plans.clone()
        } else {
            plans.join("inbox")
        };
        std::fs::remove_dir_all(&target).unwrap();
        if !missing {
            std::fs::create_dir_all(&target).unwrap();
            // Collection metadata is not an event and must not defeat the guard.
            std::fs::write(target.join(".displayname"), "Inbox\n").unwrap();
        }

        if whole_vdir {
            let before = snapshot_tree(&data);
            for _ in 0..2 {
                let error = sync_calendar_with_component(&project, None, component_kind)
                    .expect_err("an emptied calendar with history must be refused");
                assert!(error.to_string().contains("--force-delete"), "{error}");
                assert_eq!(snapshot_tree(&data), before);
            }
            // Restoring the projection releases the refusal without editing state.
            std::fs::create_dir_all(resource.parent().unwrap()).unwrap();
            std::fs::write(&resource, &resource_before).unwrap();
            sync_calendar_with_component(&project, None, component_kind).unwrap();
            assert_eq!(std::fs::read(&actions).unwrap(), actions_before);
            assert_eq!(std::fs::read(&sidecar).unwrap(), sidecar_before);
            assert_eq!(std::fs::read(&resource).unwrap(), resource_before);
        } else {
            sync_calendar_with_component(&project, None, component_kind).unwrap();
            let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
            assert_eq!(parsed.len(), 1);
            assert!(parsed[0].planned.is_none());
            assert!(!resource.exists());
            let before = snapshot_tree(&data);
            sync_calendar_with_component(&project, None, component_kind).unwrap();
            assert_eq!(snapshot_tree(&data), before);
        }
    }
}

#[test]
fn an_empty_plans_vdir_refuses_without_changing_schedules_or_sync_state() {
    absent_projection(false, true);
}

#[test]
fn a_missing_plans_vdir_refuses_without_changing_schedules_or_sync_state() {
    absent_projection(true, true);
}

#[test]
fn an_empty_collection_unschedules_when_another_collection_has_events() {
    absent_projection(false, false);
}

#[test]
fn a_missing_collection_unschedules_when_another_collection_has_events() {
    absent_projection(true, false);
}

#[test]
fn cli_refuses_missing_or_emptied_historied_calendars_and_force_delete_unschedules() {
    for codec in ["vevent", "vtodo"] {
        for missing in [true, false] {
            for unrelated_event in [false, true] {
                let env = TestEnv::new();
                env.write_config(&format!(r#"{{"plan_component":"{codec}"}}"#));
                env.write_actions(
                    "inbox.actions",
                    "[ ] Keep @2026-04-20 #019baaec-00b6-7991-be34-94b6821261c0\n",
                );
                env.write_actions(
                    "work.actions",
                    "[ ] Work @2026-04-21 #019baaec-00b6-7991-be34-94b6821261c1\n",
                );
                env.command().args(["sync", "calendar"]).assert().success();
                let plans = env.data_dir.join("plans");
                std::fs::remove_dir_all(&plans).unwrap();
                if !missing {
                    std::fs::create_dir_all(plans.join("inbox")).unwrap();
                    std::fs::create_dir_all(plans.join("work")).unwrap();
                    std::fs::write(plans.join("inbox/.displayname"), "Inbox\n").unwrap();
                }
                if unrelated_event {
                    // A never-synced collection must not mask the loss of every
                    // collection that has sync history.
                    env.write_actions("fresh.actions", "");
                    env.write_plan_ics("fresh", "foreign.ics", &["Unrelated"]);
                }
                let before = snapshot_tree(&env.data_dir);
                for dry_run in [false, true] {
                    let mut command = env.command();
                    command.args(["sync", "calendar"]);
                    if dry_run {
                        command.arg("--dry-run");
                    }
                    command.assert().code(1).stderr(contains("--force-delete"));
                    assert_eq!(snapshot_tree(&env.data_dir), before);
                }
                env.command()
                    .args(["sync", "calendar", "--force-delete", "--dry-run"])
                    .assert()
                    .success()
                    .stdout(contains("unscheduled"));
                assert_eq!(snapshot_tree(&env.data_dir), before);
                env.command()
                    .args(["sync", "calendar", "--force-delete"])
                    .assert()
                    .success();
                for charter in ["inbox", "work"] {
                    let source = std::fs::read_to_string(
                        env.data_dir.join(format!("charters/{charter}.actions")),
                    )
                    .unwrap();
                    let actions = parse_actions(&source).unwrap();
                    assert_eq!(actions.len(), 1);
                    assert!(actions[0].planned.is_none(), "{source}");
                }
                let store = read_plans_sync_store(&env.data_dir, &plans).unwrap();
                assert!(!store.actions.contains_key(
                    &Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261c0").unwrap()
                ));
            }
        }
    }
}

#[test]
fn a_moved_action_and_never_synced_event_cannot_mask_an_emptied_historied_collection() {
    for (codec, component) in [("vevent", "VEVENT"), ("vtodo", "VTODO")] {
        for missing in [false, true] {
            let env = TestEnv::new();
            env.write_config(&format!(r#"{{"plan_component":"{codec}"}}"#));
            let id = "019baaec-00b6-7991-be34-94b6821261c0";
            let source = format!("[ ] Keep @2026-04-20 #{id}\n");
            env.write_actions("inbox.actions", &source);
            env.command().args(["sync", "calendar"]).assert().success();

            // Move the synced Action in plaintext, but leave only a new phone
            // event in its destination collection. Neither ownership nor an
            // unrelated UID is evidence that any synced event survived.
            env.write_actions("inbox.actions", "");
            env.write_actions("work.actions", &source);
            env.write_text(
                "plans/work/phone.ics",
                &format!(
                    "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:{component}\r\nUID:never-synced-phone-event\r\nSUMMARY:Phone event\r\nDTSTART;VALUE=DATE:20260421\r\nEND:{component}\r\nEND:VCALENDAR\r\n"
                ),
            );
            let inbox = env.data_dir.join("plans/inbox");
            std::fs::remove_dir_all(&inbox).unwrap();
            if !missing {
                std::fs::create_dir_all(&inbox).unwrap();
            }

            let before = snapshot_tree(&env.data_dir);
            for dry_run in [false, true] {
                let mut command = env.command();
                command.args(["sync", "calendar"]);
                if dry_run {
                    command.arg("--dry-run");
                }
                command.assert().code(1).stderr(contains("--force-delete"));
                assert_eq!(snapshot_tree(&env.data_dir), before);
            }
            env.command()
                .args(["sync", "calendar", "--force-delete", "--dry-run"])
                .assert()
                .success()
                .stdout(contains("unscheduled"));
            assert_eq!(snapshot_tree(&env.data_dir), before);
        }
    }
}

#[test]
fn a_surviving_legacy_recurring_event_is_evidence_via_its_synced_occurrence_link() {
    // Only a VTODO series still reaches the legacy path when first synced; a
    // new VEVENT series becomes a Habit. The evidence check is codec-neutral.
    #[allow(clippy::single_element_loop)]
    for (codec, component) in [("vtodo", "VTODO")] {
        let env = TestEnv::new();
        env.write_config(&format!(r#"{{"plan_component":"{codec}"}}"#));
        let deleted_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261c0").unwrap();
        env.write_actions(
            "inbox.actions",
            &format!("[ ] Delete @2026-04-20 #{deleted_id}\n"),
        );
        env.write_actions("work.actions", "");
        env.write_text(
            "plans/work/series.ics",
            &format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\nBEGIN:{component}\r\nUID:legacy-series@example.com\r\nSUMMARY:Series\r\nDTSTART:20370105T100000Z\r\nRRULE:FREQ=DAILY\r\nEND:{component}\r\nEND:VCALENDAR\r\n"
            ),
        );
        env.command().args(["sync", "calendar"]).assert().success();
        let work_path = env.data_dir.join("charters/work.actions");
        let work_before = std::fs::read(&work_path).unwrap();
        let work = parse_actions(std::str::from_utf8(&work_before).unwrap()).unwrap();
        assert_eq!(work.len(), 1);
        let occurrence_id = work[0].id;
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(env.data_dir.join("charters/.work.json")).unwrap(),
        )
        .unwrap();
        let link = sidecar.actions[&occurrence_id.to_string()]
            .plan
            .as_ref()
            .unwrap();
        assert_eq!(link.uid, "legacy-series@example.com");
        assert!(link.occurrence_key.is_some());

        // Emulate legacy history: only the occurrence's schedule bases survive,
        // with neither a store UID nor a master entry keyed by the Plan ID.
        let plans = env.data_dir.join("plans");
        let mut store = read_plans_sync_store(&env.data_dir, &plans).unwrap();
        assert!(store.actions.contains_key(&occurrence_id));
        store
            .actions
            .retain(|id, _| *id == occurrence_id || *id == deleted_id);
        store.actions.get_mut(&occurrence_id).unwrap().remove("uid");
        std::fs::write(
            env.data_dir.join("sync/plans.json"),
            serde_json::to_vec_pretty(&store).unwrap(),
        )
        .unwrap();
        std::fs::remove_dir_all(plans.join("inbox")).unwrap();
        std::fs::create_dir_all(plans.join("inbox")).unwrap();
        let before = snapshot_tree(&env.data_dir);
        env.command()
            .args(["sync", "calendar", "--dry-run"])
            .assert()
            .success()
            .stdout(contains("unscheduled"));
        assert_eq!(snapshot_tree(&env.data_dir), before);
        env.command().args(["sync", "calendar"]).assert().success();
        assert_eq!(std::fs::read(&work_path).unwrap(), work_before);
        assert!(plans.join("work/series.ics").exists());
        let inbox = parse_actions(
            &std::fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap(),
        )
        .unwrap();
        assert!(inbox[0].planned.is_none());
    }
}

#[test]
fn habit_only_history_also_refuses_an_emptied_calendar_without_lowering_steps() {
    let env = TestEnv::new();
    env.write_actions("next.habits.actions", "[=] Review @2026-11-09 R:FREQ=DAILY;COUNT=3 #01951111-0000-7000-8000-000000000091\n  >[ ] Keep step #01951111-0000-7000-8000-000000000092\n");
    env.command().args(["sync", "calendar"]).assert().success();
    std::fs::remove_dir_all(env.data_dir.join("plans")).unwrap();
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .args(["sync", "calendar"])
        .assert()
        .code(1)
        .stderr(contains("--force-delete"));
    assert_eq!(snapshot_tree(&env.data_dir), before);
    assert!(!env.data_dir.join("charters/next.actions").exists());
}

#[test]
fn first_sync_publishes_into_missing_or_empty_vdir_without_force_delete() {
    for codec in ["vevent", "vtodo"] {
        for missing in [true, false] {
            let env = TestEnv::new();
            env.write_config(&format!(r#"{{"plan_component":"{codec}"}}"#));
            let id = "019baaec-00b6-7991-be34-94b6821261c0";
            env.write_actions("inbox.actions", &format!("[ ] First @2026-04-20 #{id}\n"));
            if !missing {
                std::fs::create_dir_all(env.data_dir.join("plans/inbox")).unwrap();
            }
            env.command().args(["sync", "calendar"]).assert().success();
            assert!(env.data_dir.join(format!("plans/inbox/{id}.ics")).exists());
        }
    }
}

#[test]
fn moving_a_synced_action_to_a_new_collection_does_not_duplicate_or_defer_it() {
    for codec in ["vevent", "vtodo"] {
        let env = TestEnv::new();
        env.write_config(&format!(r#"{{"plan_component":"{codec}"}}"#));
        let id = "019baaec-00b6-7991-be34-94b6821261c0";
        let source = format!("[ ] Keep @2026-04-20T10:00:00Z #{id}\n");
        env.write_actions("inbox.actions", &source);
        env.command().args(["sync", "calendar"]).assert().success();
        env.write_actions("inbox.actions", "");
        env.write_actions(
            "work.actions",
            &format!("{source}[ ] New @2026-04-21 #019baaec-00b6-7991-be34-94b6821261c1\n"),
        );
        env.command().args(["sync", "calendar"]).assert().success();
        let inbox = std::fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
        let work = std::fs::read_to_string(env.data_dir.join("charters/work.actions")).unwrap();
        assert!(parse_actions(&inbox).unwrap().is_empty(), "{inbox}");
        let parsed = parse_actions(&work).unwrap();
        assert_eq!(parsed.len(), 2, "{work}");
        assert_eq!(parsed[0].id.to_string(), id);
        assert!(work.contains("@2026-04-20T10:00"), "{work}");
        assert!(
            env.data_dir
                .join("plans/work/019baaec-00b6-7991-be34-94b6821261c1.ics")
                .exists()
        );
    }
}

#[test]
fn partial_calendar_deletion_unschedules_unlinks_and_can_be_rescheduled_in_both_codecs() {
    for (index, component_kind) in [PlanComponentKind::VEvent, PlanComponentKind::VTodo]
        .into_iter()
        .enumerate()
    {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let plans_root = project.join(".clearhead/plans");
        let actions = project.join(".clearhead/charters/inbox.actions");
        std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
        std::fs::create_dir_all(plans_root.join("inbox")).unwrap();
        let action_id =
            Uuid::parse_str(&format!("019baaec-00b6-7991-be34-94b6821261c{index}")).unwrap();
        // Retain an event to exercise deletion within a populated collection.
        let survivor_id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261cf").unwrap();
        let survivor = format!("[ ] Still here @2026-04-21T10:00:00+00:00 #{survivor_id}\n");
        std::fs::write(
            &actions,
            format!(
                "[-] Keep me $detail$ @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !4 +local #{action_id}\n{survivor}"
            ),
        )
        .unwrap();

        sync_calendar_with_component(&project, None, component_kind).unwrap();
        let resource = plans_root.join(format!("inbox/{action_id}.ics"));
        assert!(resource.exists());
        let survivor_resource = plans_root.join(format!("inbox/{survivor_id}.ics"));
        let survivor_bytes = std::fs::read(&survivor_resource).unwrap();
        let original_store = read_plans_sync_store(&project, &plans_root).unwrap();
        std::fs::remove_file(&resource).unwrap();

        sync_calendar_with_component(&project, None, component_kind).unwrap();

        let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(parsed.len(), 2);
        let action = parsed.iter().find(|action| action.id == action_id).unwrap();
        assert_eq!(action.id, action_id);
        assert_eq!(action.state, ActionState::InProgress);
        assert_eq!(action.name, "Keep me");
        assert_eq!(action.description.as_deref(), Some("detail"));
        assert_eq!(action.priority, Some(4));
        assert_eq!(
            action.contexts.as_deref(),
            Some(["local".into()].as_slice())
        );
        assert!(clearhead_core::domain::time::planned_start(action.planned.as_ref()).is_none());
        assert!(
            action.due_date.is_some(),
            "the window is not calendar data and survives the Plan's deletion"
        );
        assert!(!resource.exists(), "deleted Plan must not be recreated");
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert!(!sidecar.actions.contains_key(&action_id.to_string()));
        let store = read_plans_sync_store(&project, &plans_root).unwrap();
        assert!(!store.actions.contains_key(&action_id));
        assert_eq!(
            store.actions[&survivor_id],
            original_store.actions[&survivor_id]
        );
        assert_eq!(std::fs::read(&survivor_resource).unwrap(), survivor_bytes);

        // Repeating deletion reconciliation is a no-op.
        sync_calendar_with_component(&project, None, component_kind).unwrap();
        assert!(!resource.exists());

        // Scheduling the preserved Action again creates a fresh canonical Plan.
        std::fs::write(
            &actions,
            format!(
                "[-] Keep me $detail$ @2026-04-22T10:00:00+00:00 :2026-04-22T11:00:00+00:00 !4 +local #{action_id}\n{survivor}"
            ),
        )
        .unwrap();
        sync_calendar_with_component(&project, None, component_kind).unwrap();
        let rendered = std::fs::read_to_string(&resource).unwrap();
        match component_kind {
            PlanComponentKind::VEvent => assert!(rendered.contains("BEGIN:VEVENT")),
            PlanComponentKind::VTodo => assert!(rendered.contains("BEGIN:VTODO")),
        }
        let sidecar = parse_sidecar(
            &std::fs::read_to_string(actions.parent().unwrap().join(".inbox.json")).unwrap(),
        )
        .unwrap();
        assert_eq!(
            sidecar.actions[&action_id.to_string()]
                .plan
                .as_ref()
                .unwrap()
                .uid,
            action_id.to_string()
        );
    }
}
