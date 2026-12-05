#![cfg(feature = "formatting")]

use std::path::{Path, PathBuf};

use clearhead_core::domain::time::Planned;
use clearhead_core::workspace::calendar::ics::{occurrence_action_id, parse_ics};
use clearhead_core::workspace::calendar::reconcile::{
    CalendarSyncPreparationInput, SyncActionResourceState, SyncReport, prepare_sync,
};
use clearhead_core::workspace::calendar::sync_store::PlansSyncStore;
use clearhead_core::workspace::resource::{Effect, ExpectedResource, ResourceLocation};
use clearhead_core::workspace::sidecar::CharterMetadata;
use clearhead_core::workspace::{Workspace, WorkspacePath};
use clearhead_core::{Action, Charter, MarkdownCharter};
use uuid::Uuid;

#[test]
fn linked_one_off_resource_never_materializes_a_recurring_token() {
    for component in ["VEVENT", "VTODO"] {
        let id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261a1").unwrap();
        let source = format!(
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:{component}\r\nUID:{id}\r\nSUMMARY:One-off rehearsal\r\nDTSTART:20270105T090000Z\r\nEND:{component}\r\nEND:VCALENDAR\r\n"
        );
        let plan = parse_ics(&source, Path::new("next/rehearsal.ics"))
            .unwrap()
            .remove(0);
        let planned: Planned = "2027-01-05T09:00Z".parse().unwrap();
        let copy_id = occurrence_action_id(&id.to_string(), "20270105T090000Z");
        let mut charter: MarkdownCharter = Charter {
            actions: vec![Action {
                id,
                name: "One-off rehearsal".into(),
                plan_id: Some(plan.plan.id),
                planned: Some(planned),
                ..Default::default()
            }],
            ..Default::default()
        }
        .into();
        charter.plans = vec![plan];
        let actions_file = PathBuf::from("next.actions");
        charter.actions_file = Some(actions_file.clone());
        let location = |path| ResourceLocation::workspace(WorkspacePath::new(path).unwrap());
        let input = CalendarSyncPreparationInput {
            workspace: Workspace::from_parts(
                PathBuf::from("/workspace"),
                None,
                None,
                Uuid::now_v7().to_string(),
                vec![charter],
            ),
            store: PlansSyncStore::new(Path::new("/workspace/plans")),
            action_resources: vec![SyncActionResourceState {
                actions_file,
                location: location("charters/next.actions"),
                expected: ExpectedResource::Missing,
                sidecar_location: location("charters/.next.json"),
                sidecar_expected: ExpectedResource::Missing,
                sidecar: CharterMetadata::default(),
            }],
            plan_links: vec![],
            plan_unlinks: vec![],
            mirror_resources: vec![],
            calendar_writes: vec![],
            habit_writes: vec![],
            habit_series: Default::default(),
            codec_migrations: vec![],
            templates: vec![],
            observed_resources: vec![],
            now: "2026-12-05T00:00:00Z".parse().unwrap(),
            store_location: location("sync/plans.json"),
            store_expected: ExpectedResource::Missing,
        };
        let (batch, _) = prepare_sync(input, &SyncReport::default()).unwrap();
        for effect in batch.effects() {
            if let Effect::Write { path, bytes } = effect {
                assert_ne!(
                    path.path.as_str(),
                    "charters/next.actions",
                    "a linked one-off must not rewrite Actions: {}",
                    String::from_utf8_lossy(bytes)
                );
                assert!(
                    !String::from_utf8_lossy(bytes).contains(&copy_id.to_string()),
                    "a one-off must not create occurrence metadata or merge bases"
                );
            }
        }
    }
}
