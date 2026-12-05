use clearhead_cli::filesystem::calendar::{read_plans_sync_store, sync_calendar_with_component};
use clearhead_core::PlanComponentKind;
use clearhead_core::domain::ActionState;
use clearhead_core::workspace::{parse_actions, parse_sidecar};
use uuid::Uuid;

#[test]
fn calendar_deletion_unschedules_unlinks_and_can_be_rescheduled_in_both_codecs() {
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
        std::fs::write(
            &actions,
            format!(
                "[-] Keep me $detail$ @2026-04-20T10:00:00+00:00 :2026-04-20T11:00:00+00:00 !4 +local #{action_id}\n"
            ),
        )
        .unwrap();

        sync_calendar_with_component(&project, None, component_kind).unwrap();
        let resource = plans_root.join(format!("inbox/{action_id}.ics"));
        assert!(resource.exists());
        std::fs::remove_file(&resource).unwrap();

        sync_calendar_with_component(&project, None, component_kind).unwrap();

        let parsed = parse_actions(&std::fs::read_to_string(&actions).unwrap()).unwrap();
        assert_eq!(parsed.len(), 1);
        let action = &parsed[0];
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

        // Repeating deletion reconciliation is a no-op.
        sync_calendar_with_component(&project, None, component_kind).unwrap();
        assert!(!resource.exists());

        // Scheduling the preserved Action again creates a fresh canonical Plan.
        std::fs::write(
            &actions,
            format!(
                "[-] Keep me $detail$ @2026-04-22T10:00:00+00:00 :2026-04-22T11:00:00+00:00 !4 +local #{action_id}\n"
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
