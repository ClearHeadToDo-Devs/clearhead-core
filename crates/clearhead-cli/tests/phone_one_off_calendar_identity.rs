use clearhead_cli::filesystem::calendar::{
    plans_sync_store_path, read_calendar_resources, read_plans_sync_store, sync_calendar,
};
use clearhead_core::workspace::{parse_actions, parse_sidecar};

#[test]
fn future_phone_vevent_import_stays_one_v7_action_across_three_syncs() {
    assert_future_phone_one_off_import("VEVENT");
}

#[test]
fn future_phone_vtodo_import_stays_one_v7_action_across_three_syncs() {
    assert_future_phone_one_off_import("VTODO");
}

fn assert_future_phone_one_off_import(component: &str) {
    let start = chrono::Utc::now() + chrono::Duration::days(30);
    let dtstart = start.format("%Y%m%dT%H%M00Z").to_string();
    let temp = tempfile::tempdir().unwrap();
    let project = temp.path().join("project");
    let plans_root = project.join(".clearhead/plans");
    let actions = project.join(".clearhead/charters/inbox.actions");
    let inbox = "01951111-0000-7000-8000-0000000000e2";
    let calendar = plans_root.join(format!("{inbox}/phone-selected-name.ics"));
    let sidecar = actions.parent().unwrap().join(".inbox.json");
    std::fs::create_dir_all(actions.parent().unwrap()).unwrap();
    std::fs::create_dir_all(calendar.parent().unwrap()).unwrap();
    std::fs::write(&actions, "").unwrap();
    std::fs::write(
        actions.with_file_name("inbox.md"),
        format!("---\nid: {inbox}\n---\n# Inbox\n"),
    )
    .unwrap();
    let uid = format!("phone-{component}@example.com");
    std::fs::write(
        &calendar,
        format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:{component}\r\nUID:{uid}\r\nSUMMARY:Future phone appointment\r\nDTSTART:{dtstart}\r\nEND:{component}\r\nEND:VCALENDAR\r\n"
        ),
    )
    .unwrap();
    let mut imported_id = None;
    let mut stable = None;

    for cycle in 1..=3 {
        sync_calendar(&project, None).unwrap();
        let action_bytes = std::fs::read(&actions).unwrap();
        let adopted = parse_actions(std::str::from_utf8(&action_bytes).unwrap()).unwrap();
        assert_eq!(adopted.len(), 1, "{component}, cycle {cycle}: no v5 copy");
        let action = &adopted[0];
        assert_eq!(action.id.get_version_num(), 7);
        assert_eq!(action.name, "Future phone appointment");
        if let Some(id) = imported_id {
            assert_eq!(action.id, id, "the imported v7 identity must survive");
        }
        imported_id = Some(action.id);
        let metadata = parse_sidecar(&std::fs::read_to_string(&sidecar).unwrap()).unwrap();
        let link = metadata.actions[&action.id.to_string()]
            .plan
            .as_ref()
            .unwrap();
        assert_eq!(link.uid, uid);
        assert!(link.occurrence_key.is_none());
        assert_eq!(read_calendar_resources(&project).unwrap().len(), 1);
        assert!(calendar.exists(), "retain the phone-selected resource path");
        let store = read_plans_sync_store(&project, &plans_root).unwrap();
        assert_eq!(store.actions.len(), 1, "no v5 copy in the merge base");
        assert!(store.actions.contains_key(&action.id));

        let snapshot = (
            action_bytes,
            std::fs::read(&sidecar).unwrap(),
            std::fs::read(&calendar).unwrap(),
            std::fs::read(plans_sync_store_path(&project)).unwrap(),
        );
        if let Some(previous) = &stable {
            assert_eq!(
                &snapshot, previous,
                "{component}, cycle {cycle}: byte-stable"
            );
        }
        stable = Some(snapshot);
    }
}
