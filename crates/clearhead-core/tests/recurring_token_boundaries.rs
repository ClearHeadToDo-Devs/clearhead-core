#![cfg(feature = "formatting")]

use std::path::{Path, PathBuf};

use clearhead_core::workspace::calendar::habit_adoption::PlanResourceState;
use clearhead_core::workspace::calendar::ics::{occurrence_action_id, parse_ics};
use clearhead_core::workspace::calendar::reconcile::{
    MaterializedOccurrenceArchiveState, MaterializedOccurrencePreparationInput,
    SyncActionResourceState, fold_materialized_occurrence_resolution,
};
use clearhead_core::workspace::calendar::sync_store::{PlansSyncStore, UID_FIELD};
use clearhead_core::workspace::resource::{
    Effect, ExpectedResource, ResourceLocation, ResourcePrecondition,
};
use clearhead_core::workspace::{Workspace, WorkspacePath, parse_sidecar};
use clearhead_core::{Action, Charter, MarkdownCharter, OccurrenceOp};
use uuid::Uuid;

fn location(path: &str) -> ResourceLocation {
    ResourceLocation::workspace(WorkspacePath::new(path).unwrap())
}

fn resolution_input(
    component: &str,
    recurring: bool,
    archived: bool,
    operation: OccurrenceOp,
) -> MaterializedOccurrencePreparationInput {
    let uid = "phone@example.com";
    let slot = "20270105T090000Z";
    let source = format!(
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:{component}\r\nUID:{uid}\r\nSUMMARY:Phone appointment\r\nDTSTART:{slot}\r\n{}END:{component}\r\nEND:VCALENDAR\r\n",
        if recurring {
            "RRULE:FREQ=WEEKLY\r\n"
        } else {
            ""
        },
    );
    let plan = parse_ics(&source, Path::new("next/phone.ics"))
        .unwrap()
        .remove(0);
    let occurrence_id = occurrence_action_id(uid, slot);
    let action = Action {
        id: occurrence_id,
        name: "Phone appointment".into(),
        plan_id: Some(plan.plan.id),
        external_occurrence_key: Some(slot.into()),
        planned: Some("2027-01-05T09:00Z".parse().unwrap()),
        ..Default::default()
    };
    let mut charter: MarkdownCharter = Charter {
        actions: vec![action.clone()],
        ..Default::default()
    }
    .into();
    charter.plans = vec![plan];
    let actions_file = PathBuf::from("next.actions");
    charter.actions_file = Some(actions_file.clone());
    let sidecar = parse_sidecar(&format!(
        r#"{{"actions":{{"{occurrence_id}":{{"plan":{{"uid":"{uid}","occurrence_key":"{slot}"}}}}}}}}"#,
    ))
    .unwrap();
    let mut store = PlansSyncStore::new(Path::new("/workspace/plans"));
    store.stamp(occurrence_id, UID_FIELD, &uid).unwrap();
    let plan_location = location("plans/next/phone.ics");
    let observed_resources = vec![ResourcePrecondition {
        path: plan_location.clone(),
        expected: ExpectedResource::Missing,
    }];
    MaterializedOccurrencePreparationInput {
        workspace: Workspace::from_parts(
            PathBuf::from("/workspace"),
            None,
            None,
            Uuid::now_v7().to_string(),
            vec![charter],
        ),
        store,
        occurrence_id,
        operation,
        now: "2027-01-05T09:00:00Z".parse().unwrap(),
        plan_resources: vec![PlanResourceState {
            location: plan_location,
            source,
            expected: ExpectedResource::Missing,
        }],
        action_resources: vec![SyncActionResourceState {
            actions_file,
            location: location("charters/next.actions"),
            expected: ExpectedResource::Missing,
            sidecar_location: location("charters/.next.json"),
            sidecar_expected: ExpectedResource::Missing,
            sidecar: sidecar.clone(),
        }],
        templates: vec![],
        archive: archived.then(|| MaterializedOccurrenceArchiveState {
            action,
            metadata: sidecar,
            sidecar_location: location("charters/.next.completed.json"),
            sidecar_expected: ExpectedResource::Missing,
        }),
        observed_resources,
        store_location: location("sync/plans.json"),
        store_expected: ExpectedResource::Missing,
    }
}

fn snapshot(input: &MaterializedOccurrencePreparationInput) -> serde_json::Value {
    serde_json::json!({
        "actions": input.workspace.charters[0].actions.iter().map(|a| &a.action).collect::<Vec<_>>(),
        "sidecar": input.action_resources[0].sidecar,
        "archive": input.archive.as_ref().map(|archive| &archive.metadata),
        "store": input.store,
        "calendar": input.plan_resources[0].source,
    })
}

#[test]
fn one_off_legacy_occurrence_links_cannot_write_deviations_or_advance_tokens() {
    let at = "2027-01-05T09:00:00Z".parse().unwrap();
    for component in ["VEVENT", "VTODO"] {
        for archived in [false, true] {
            for operation in [
                OccurrenceOp::Complete { at },
                OccurrenceOp::Skip,
                OccurrenceOp::Reschedule {
                    scheduled_at: Some(at + chrono::Duration::hours(1)),
                    scheduled_end: None,
                },
            ] {
                let mut input = resolution_input(component, false, archived, operation);
                let before = snapshot(&input);
                for _ in 0..2 {
                    let (batch, changed) =
                        fold_materialized_occurrence_resolution(&mut input).unwrap();
                    assert!(!changed, "{component}, archived {archived}");
                    assert!(
                        batch.effects().is_empty(),
                        "no RECURRENCE-ID or EXDATE writes"
                    );
                    assert_eq!(batch.preconditions(), input.observed_resources);
                    assert_eq!(snapshot(&input), before, "not a migration of legacy copies");
                }
            }
        }
    }
}

#[test]
fn recurring_occurrence_resolution_still_writes_the_deviation_and_next_token() {
    let at = "2027-01-05T09:00:00Z".parse().unwrap();
    for component in ["VEVENT", "VTODO"] {
        let mut input = resolution_input(component, true, false, OccurrenceOp::Complete { at });
        let (batch, changed) = fold_materialized_occurrence_resolution(&mut input).unwrap();
        assert!(changed);
        let calendar = batch
            .effects()
            .iter()
            .find_map(|effect| match effect {
                Effect::Write { path, bytes } if path == &location("plans/next/phone.ics") => {
                    Some(std::str::from_utf8(bytes).unwrap())
                }
                _ => None,
            })
            .unwrap();
        assert!(calendar.contains("RRULE:FREQ=WEEKLY"));
        if component == "VTODO" {
            assert!(calendar.contains("RECURRENCE-ID:20270105T090000Z"));
        }
        let actions = &input.workspace.charters[0].actions;
        assert_eq!(actions.len(), 2);
        assert_eq!(actions[0].action.plan_id, None);
        assert_eq!(actions[1].action.id.get_version_num(), 5);
        assert_eq!(
            actions[1].action.external_occurrence_key.as_deref(),
            Some("20270112T090000Z")
        );
    }
}
