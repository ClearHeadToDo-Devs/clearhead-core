use clearhead_cli::filesystem::{
    calendar::{read_calendar_resources, read_plans_sync_store, sync_calendar_with_component},
    init_workspace, insert_action, load_domain_model,
};
use clearhead_core::config::PlanComponentKind;
use clearhead_core::workspace::InitRequest;
use clearhead_core::workspace::calendar::ics::plan_id_from_ics_uid;
use clearhead_core::workspace::sidecar::parse_sidecar;
use clearhead_core::{Action, ActionState};
use uuid::Uuid;

#[test]
fn user_workspace_one_off_stays_one_action_after_three_calendar_syncs() {
    for component in [PlanComponentKind::VEvent, PlanComponentKind::VTodo] {
        for block in ["2027-01-05T09:00Z", "2027-01-05T09:00Z/2027-01-05T10:00Z"] {
            let temp = tempfile::tempdir().unwrap();
            // User scope has no .clearhead wrapper, just as `init --user` does.
            let root = temp.path().join("user-data");
            init_workspace(
                &root,
                &InitRequest {
                    name: "Rehearsal".into(),
                    workspace_id: Uuid::now_v7(),
                    root_id: Uuid::now_v7(),
                    root_objective_id: Uuid::now_v7(),
                    created_at: "2026-12-05".into(),
                },
            )
            .unwrap();
            let actions_path = root.join("charters/next.actions");
            let action = Action {
                name: "One-off rehearsal".into(),
                planned: Some(block.parse().unwrap()),
                ..Default::default()
            };
            let id = insert_action(&root, &actions_path, action, None)
                .unwrap()
                .action_id;
            let expected_plan_id = plan_id_from_ics_uid(&id.to_string());
            let mut stable = None;

            for cycle in 1..=3 {
                sync_calendar_with_component(&root, None, component).unwrap();
                let model = load_domain_model(&root).unwrap();
                let actions = model.all_actions();
                assert_eq!(actions.len(), 1, "{component:?}, {block}, cycle {cycle}");
                let action = actions[0];
                assert_eq!(
                    action.id, id,
                    "no uuid-v5 realization may replace the Action"
                );
                assert_eq!(action.state, ActionState::NotStarted);
                assert_eq!(action.planned, Some(block.parse().unwrap()));
                assert_eq!(action.plan_id, Some(expected_plan_id));
                assert!(action.external_occurrence_key.is_none());

                let resources = read_calendar_resources(&root).unwrap();
                assert_eq!(resources.len(), 1, "plans vdir must hold one resource");
                let source = String::from_utf8(resources[0].bytes.clone()).unwrap();
                assert!(source.contains(&format!("UID:{id}")));
                assert!(!source.contains("RRULE"));
                let sidecar = std::fs::read_to_string(root.join("charters/.next.json")).unwrap();
                let metadata = parse_sidecar(&sidecar).unwrap();
                let link = metadata.actions[&id.to_string()].plan.as_ref().unwrap();
                assert_eq!(link.uid, id.to_string());
                assert!(link.occurrence_key.is_none());
                let store = read_plans_sync_store(&root, &root.join("plans")).unwrap();
                assert_eq!(store.actions.len(), 1);
                assert!(store.actions.contains_key(&id));

                let snapshot = (
                    std::fs::read_to_string(&actions_path).unwrap(),
                    sidecar,
                    source,
                    std::fs::read_to_string(root.join("sync/plans.json")).unwrap(),
                );
                if let Some(previous) = &stable {
                    assert_eq!(&snapshot, previous, "repeat sync must be byte-stable");
                }
                stable = Some(snapshot);
            }
        }
    }
}
