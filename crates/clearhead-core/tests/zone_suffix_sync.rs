//! A zone written in the text (`2027-03-10T09:00[Asia/Tokyo]`) survives a sync
//! to the calendar and back (platform Decision 81, ics_schedule_spec.md).

use std::path::Path;

use chrono::{DateTime, Local};
use clearhead_core::Action;
use clearhead_core::Charter;
use clearhead_core::config::PlanComponentKind;
use clearhead_core::domain::DomainModel;
use clearhead_core::domain::time::{Planned, with_planned_start};
use clearhead_core::workspace::calendar::ics::parse_ics;
use clearhead_core::workspace::calendar::reconcile::{
    Reconcile, SyncField, plan_one_off_sync_in, render_action_mirror,
};
use clearhead_core::workspace::calendar::sync_store::{
    PlansSyncStore, SCHEDULED_AT_FIELD, SCHEDULED_END_FIELD,
};
use uuid::Uuid;

const HOST: &str = "America/Los_Angeles";
const BLOCK: &str = "2027-03-10T09:00[Asia/Tokyo]/2027-03-10T17:00[Asia/Tokyo]";

fn action(id: Uuid, written: &str) -> Action {
    Action {
        id,
        name: "Tokyo day".into(),
        planned: Some(written.parse().unwrap()),
        ..Default::default()
    }
}

fn render(action: &Action, kind: PlanComponentKind) -> String {
    render_action_mirror(
        None,
        &action.id.to_string(),
        action,
        &[SyncField::ScheduledAt, SyncField::ScheduledEnd],
        kind,
        Some(HOST),
    )
    .unwrap()
}

#[test]
fn a_written_zone_goes_to_the_calendar_as_its_tzid() {
    let id = Uuid::now_v7();
    for kind in [PlanComponentKind::VEvent, PlanComponentKind::VTodo] {
        let output = render(&action(id, BLOCK), kind);
        assert!(
            output.contains("DTSTART;TZID=Asia/Tokyo:20270310T090000"),
            "{output}"
        );
        if kind == PlanComponentKind::VEvent {
            assert!(
                output.contains("DTEND;TZID=Asia/Tokyo:20270310T170000"),
                "{output}"
            );
        }
        assert!(output.contains("TZID:Asia/Tokyo\r\n"), "{output}");
        assert!(!output.contains(HOST), "{output}");
    }
}

fn synced(
    written: &str,
    calendar: &str,
) -> clearhead_core::workspace::calendar::reconcile::SyncReport {
    let id = Uuid::now_v7();
    let action = action(id, written);
    let plans = parse_ics(
        &calendar.replace("UID-HERE", &id.to_string()),
        Path::new("p.ics"),
    )
    .unwrap();
    let action = Action {
        plan_id: Some(plans[0].plan.id),
        ..action
    };
    let planned = action.planned.unwrap();
    let mut store = PlansSyncStore::new(Path::new("/workspace/plans"));
    store
        .stamp(id, SCHEDULED_AT_FIELD, &Some(planned.start.at()))
        .unwrap();
    store
        .stamp(
            id,
            SCHEDULED_END_FIELD,
            &planned.end.map(|end| end.end_instant()),
        )
        .unwrap();
    let model = DomainModel {
        objectives: vec![],
        charters: vec![Charter {
            actions: vec![action],
            ..Default::default()
        }],
    };
    plan_one_off_sync_in(&model, &store, &plans, Some(HOST)).unwrap()
}

fn event(dtstart: &str, dtend: &str) -> String {
    format!(
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:UID-HERE\r\nSUMMARY:Tokyo day\r\n{dtstart}\r\n{dtend}\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
    )
}

#[test]
fn a_block_in_its_written_zone_is_left_alone() {
    let report = synced(
        BLOCK,
        &event(
            "DTSTART;TZID=Asia/Tokyo:20270310T090000",
            "DTEND;TZID=Asia/Tokyo:20270310T170000",
        ),
    );
    // Only the text fields, which have no base here, report; the block is agreed.
    for entry in &report.entries {
        assert_eq!(entry.scheduled_at, Reconcile::NoOp, "{entry:?}");
        assert_eq!(entry.scheduled_end, Reconcile::NoOp, "{entry:?}");
    }
}

#[test]
fn a_block_held_in_the_hosts_zone_is_written_again_in_the_written_zone() {
    let report = synced(
        BLOCK,
        &event(
            "DTSTART;TZID=America/Los_Angeles:20270309T160000",
            "DTEND;TZID=America/Los_Angeles:20270310T000000",
        ),
    );
    assert_eq!(report.entries.len(), 1, "{:?}", report.entries);
    assert!(matches!(
        report.entries[0].scheduled_at,
        Reconcile::TakeAction(_)
    ));
}

#[test]
fn a_move_made_in_another_zone_keeps_the_zone_in_the_text() {
    let moved: DateTime<Local> = DateTime::parse_from_rfc3339("2027-03-10T10:00:00+09:00")
        .unwrap()
        .with_timezone(&Local);
    let planned: Planned = BLOCK.parse().unwrap();
    let planned = with_planned_start(Some(planned), Some(moved)).unwrap();
    assert_eq!(
        planned.to_string(),
        "2027-03-10T10:00[Asia/Tokyo]/2027-03-10T18:00[Asia/Tokyo]"
    );
    // The phone, abroad, moved it an hour later and wrote it in UTC.
    let report = synced(
        BLOCK,
        &event("DTSTART:20270310T010000Z", "DTEND:20270310T090000Z"),
    );
    assert_eq!(
        report.entries[0].scheduled_at,
        Reconcile::TakeCalendar(Some(moved.with_timezone(&Local)))
    );
}
