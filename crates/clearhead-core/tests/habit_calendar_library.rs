//! Measure the typed icalendar round trip before replacing lossless series edits.

use std::collections::BTreeMap;

use clearhead_core::workspace::calendar::habit_projection::plan_habit_exports;
use clearhead_core::workspace::calendar::sync_store::PlansSyncStore;
use clearhead_core::workspace::{
    MountInventory, MountReadEvidence, ResourceRevision, ResourceSnapshot, Workspace,
    WorkspaceAssemblyInput, WorkspaceInventory, WorkspaceMounts, WorkspacePath, WorkspaceSnapshot,
    assemble_workspace,
};
use icalendar::{Calendar, Component};

#[test]
fn library_series_edit_preserves_facts_but_reorders_lines_and_augments_alarm() {
    const HABIT: &str = "01951111-0000-7000-8000-000000000061";
    let path = WorkspacePath::new("charters/review.habits.actions").unwrap();
    let revision = ResourceRevision::new("habit-revision");
    let snapshot = ResourceSnapshot::new(
        path.clone(),
        format!("[=] Review @2026-11-05 R:FREQ=DAILY;COUNT=4 #{HABIT}\n").into_bytes(),
        revision.clone(),
    );
    // The charter's document declares the id that names its calendar collection.
    let document = WorkspacePath::new("charters/review.md").unwrap();
    let document_revision = ResourceRevision::new("document-revision");
    let document_snapshot = ResourceSnapshot::new(
        document.clone(),
        b"---\nid: 01951111-0000-7000-8000-0000000000c4\n---\n# review\n".to_vec(),
        document_revision.clone(),
    );
    let input = WorkspaceAssemblyInput {
        root_charter: "workspace".into(),
        inventory: WorkspaceMounts {
            workspace: MountInventory {
                files: WorkspaceInventory::new([(path, revision), (document, document_revision)]),
                collections: Default::default(),
            },
            external_plans: None,
        },
        reads: WorkspaceMounts {
            workspace: MountReadEvidence {
                snapshot: WorkspaceSnapshot::new([snapshot, document_snapshot]).unwrap(),
                failures: vec![],
            },
            external_plans: None,
        },
        charter_ids: Default::default(),
        now: "2026-11-01T00:00:00Z".parse().unwrap(),
    };
    let read = assemble_workspace(&input).unwrap();
    let workspace = Workspace::from_parts(
        Default::default(),
        None,
        None,
        "test-workspace".into(),
        read.charters,
    );
    let now = "2026-11-01T00:00:00Z".parse().unwrap();
    let store = PlansSyncStore::new(std::path::Path::new("plans"));
    let exports =
        plan_habit_exports(&workspace, &[], &BTreeMap::new(), &store, now, None, false).unwrap();
    assert_eq!(exports.creations.len(), 1);
    let exported = &exports.creations[0].1.content;
    let alarm = "BEGIN:VALARM\r\nTRIGGER:-PT10M\r\nACTION:DISPLAY\r\nDESCRIPTION:Reminder\r\nEND:VALARM\r\n";
    let override_event = format!(
        "BEGIN:VEVENT\r\nUID:{HABIT}\r\nRECURRENCE-ID;VALUE=DATE:20261106\r\nDTSTAMP:20261101T000000Z\r\nDTSTART;VALUE=DATE:20261107\r\nSUMMARY:Moved slot\r\nEND:VEVENT\r\n"
    );
    let source = exported
        .replace(
            "END:VEVENT\r\n",
            &format!(
                "EXDATE;VALUE=DATE:20261108\r\nEXDATE;VALUE=DATE:20261109\r\nX-PEER;X-SOURCE=phone:keep-this\r\n{alarm}END:VEVENT\r\n"
            ),
        )
        .replace("END:VCALENDAR", &format!("{override_event}END:VCALENDAR"));

    let mut calendar: Calendar = source.parse().unwrap();
    let master = calendar
        .events_mut()
        .find(|event| event.property_value("RECURRENCE-ID").is_none())
        .unwrap();
    master
        .summary("Weekly review")
        .add_property("RRULE", "FREQ=WEEKLY;COUNT=4");
    let serialized = calendar.to_string();
    let expected = source
        .replace("SUMMARY:Review", "SUMMARY:Weekly review")
        .replace("RRULE:FREQ=DAILY;COUNT=4", "RRULE:FREQ=WEEKLY;COUNT=4");

    // Compare every original line, including repeated EXDATEs, parameters,
    // component boundaries and override properties, not just the edited fields.
    let line_counts = |text: &str| {
        let mut counts = BTreeMap::new();
        for line in text.lines() {
            *counts.entry(line.to_owned()).or_insert(0usize) += 1;
        }
        counts
    };
    let mut additions = line_counts(&serialized);
    for (line, count) in line_counts(&expected) {
        let actual = additions.remove(&line).unwrap_or_default();
        assert_eq!(actual, count, "changed or lost {line:?}:\n{serialized}");
    }

    // icalendar 0.17.13 adds DTSTAMP and a generated UID to VALARM. It also
    // sorts single properties and emits EXDATEs after them, losing line order.
    assert_eq!(additions.values().sum::<usize>(), 2, "{additions:?}");
    assert!(additions.keys().any(|line| line.starts_with("DTSTAMP:")));
    assert!(additions.keys().any(|line| line.starts_with("UID:")));
    let reparsed: Calendar = serialized.parse().unwrap();
    assert_eq!(reparsed.events().count(), 2);
    let master = reparsed
        .events()
        .find(|event| event.property_value("RECURRENCE-ID").is_none())
        .unwrap();
    let alarms = master.components();
    assert_eq!(alarms.len(), 1);
    assert_eq!(alarms[0].component_kind(), "VALARM");
    assert!(alarms[0].property_value("DTSTAMP").is_some());
    assert!(alarms[0].get_uid().is_some());
    assert_ne!(serialized, expected, "line order must be measured too");
    assert!(expected.contains("TRIGGER:-PT10M\r\nACTION:DISPLAY"));
    assert!(serialized.contains("ACTION:DISPLAY\r\nDESCRIPTION:Reminder\r\nTRIGGER:-PT10M"));
    assert!(expected.contains("EXDATE;VALUE=DATE:20261109\r\nX-PEER;X-SOURCE=phone:keep-this"));
    assert!(serialized.contains("X-PEER;X-SOURCE=phone:keep-this\r\nEXDATE;VALUE=DATE:20261108"));
}
