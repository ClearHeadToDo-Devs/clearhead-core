use clearhead_cli::filesystem::calendar::{
    plans_sync_store_path, preview_calendar_sync_with_component, read_plans_sync_store,
    sync_calendar_with_component,
};
use clearhead_core::PlanComponentKind;
use clearhead_core::domain::ActionState;
use clearhead_core::workspace::{parse_actions, parse_sidecar};
use uuid::Uuid;

fn absent_projection_keeps_schedules(missing: bool, whole_vdir: bool) {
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
        // A live sibling collection must not make an absent inbox look partial.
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
        let store_path = plans_sync_store_path(&project);
        let store_before = std::fs::read(&store_path).unwrap();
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

        for _ in 0..2 {
            let preview =
                preview_calendar_sync_with_component(&project, None, component_kind).unwrap();
            let result = sync_calendar_with_component(&project, None, component_kind).unwrap();
            assert_eq!(
                std::fs::read(&actions).unwrap(),
                actions_before,
                "absent projection must not unschedule the Action"
            );
            assert_eq!(std::fs::read(&sidecar).unwrap(), sidecar_before);
            assert_eq!(std::fs::read(&store_path).unwrap(), store_before);
            assert!(
                preview.report.lifecycle.is_empty(),
                "no server deletion may be planned"
            );
            assert!(result.report.lifecycle.is_empty());
            assert_eq!(preview.report.tally().take_action, 0);
            assert_eq!(result.applied.take_action, 0);
            assert_eq!(result.applied.take_calendar, 0);
            assert!(
                !resource.exists(),
                "sync must not regenerate an absent collection"
            );
            assert_eq!(target.exists(), !missing);
        }

        // Once the projection returns, its original agreement still applies.
        std::fs::create_dir_all(resource.parent().unwrap()).unwrap();
        std::fs::write(&resource, &resource_before).unwrap();
        sync_calendar_with_component(&project, None, component_kind).unwrap();
        assert_eq!(std::fs::read(&actions).unwrap(), actions_before);
        assert_eq!(std::fs::read(&sidecar).unwrap(), sidecar_before);
        assert_eq!(std::fs::read(&store_path).unwrap(), store_before);
        assert_eq!(std::fs::read(&resource).unwrap(), resource_before);
    }
}

#[test]
fn an_empty_plans_vdir_keeps_action_schedules_and_sync_state() {
    absent_projection_keeps_schedules(false, true);
}

#[test]
fn a_missing_plans_vdir_keeps_action_schedules_and_sync_state() {
    absent_projection_keeps_schedules(true, true);
}

#[test]
fn an_empty_collection_is_absent_even_when_another_collection_has_events() {
    absent_projection_keeps_schedules(false, false);
}

#[test]
fn a_missing_collection_is_absent_even_when_another_collection_has_events() {
    absent_projection_keeps_schedules(true, false);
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
        // Decision 64 protects an empty collection, not a partial deletion.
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
