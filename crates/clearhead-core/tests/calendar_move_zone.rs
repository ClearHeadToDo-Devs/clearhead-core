use chrono::{DateTime, Local};
use clearhead_core::domain::time::{Planned, with_planned_end, with_planned_start};

fn instant(value: &str) -> DateTime<Local> {
    DateTime::parse_from_rfc3339(value)
        .unwrap()
        .with_timezone(&Local)
}

#[test]
fn moving_a_planned_start_keeps_its_written_zone_and_block_length() {
    for zone in ["Z", "+05:30", "-07:00", ""] {
        for bounded in [false, true] {
            let start = format!("2037-01-05T09:00{zone}");
            let written = if bounded {
                format!("{start}/2037-01-05T10:00{zone}")
            } else {
                start
            };
            let original: Planned = written.parse().unwrap();
            let at = instant("2037-01-06T11:00:00Z");
            let moved = with_planned_start(Some(original), Some(at)).unwrap();
            assert_eq!(moved.start.offset, original.start.offset, "{written}");
            assert_eq!(moved.start.at(), at, "{written}");
            assert_eq!(moved.duration(), original.duration(), "{written}");
            assert_eq!(
                moved.end.map(|end| end.offset),
                original.end.map(|end| end.offset),
                "{written}"
            );
        }
    }
}

#[test]
fn changing_a_planned_end_keeps_its_own_written_zone() {
    for zone in ["Z", "+05:30", "-07:00", ""] {
        let written = format!("2037-01-05T09:00Z/2037-01-05T18:00{zone}");
        let original: Planned = written.parse().unwrap();
        let at = instant("2037-01-06T12:00:00Z");
        let moved = with_planned_end(Some(original), Some(at)).unwrap();
        assert_eq!(moved.start, original.start);
        let end = moved.end.unwrap();
        assert_eq!(end.offset, original.end.unwrap().offset, "{written}");
        assert_eq!(end.end_instant(), at, "{written}");
    }
}

#[cfg(feature = "formatting")]
mod reconciliation {
    use super::*;
    use std::path::{Path, PathBuf};

    use clearhead_core::domain::DomainModel;
    use clearhead_core::workspace::calendar::ics::parse_ics;
    use clearhead_core::workspace::calendar::reconcile::{
        CalendarSyncPreparationInput, Reconcile, SyncActionResourceState, plan_one_off_sync,
        prepare_sync,
    };
    use clearhead_core::workspace::calendar::sync_store::{
        PlansSyncStore, SCHEDULED_AT_FIELD, SCHEDULED_END_FIELD,
    };
    use clearhead_core::workspace::resource::{Effect, ExpectedResource, ResourceLocation};
    use clearhead_core::workspace::sidecar::CharterMetadata;
    use clearhead_core::workspace::{Workspace, WorkspacePath, parse_actions};
    use clearhead_core::{Action, Charter, MarkdownCharter};
    use uuid::Uuid;

    fn check_moves(start_zone: &str, end_zone: &str) {
        for component in ["VEVENT", "VTODO"] {
            for bounded in [false, true] {
                // Translation, resizing, start-only edit, and end-only edit.
                for (move_start, move_end, resized) in [
                    (true, true, false),
                    (true, true, true),
                    (true, false, false),
                    (false, true, false),
                ] {
                    if !bounded && !move_start {
                        continue;
                    }
                    let id = Uuid::parse_str("019baaec-00b6-7991-be34-94b6821261a1").unwrap();
                    // Keep an unchanged end after the moved start: an inverted
                    // interval is not a valid schedule round-trip fixture.
                    let end_day = if move_end { "05" } else { "08" };
                    let written = if bounded {
                        format!("2037-01-05T09:00{start_zone}/2037-01-{end_day}T18:00{end_zone}")
                    } else {
                        format!("2037-01-05T09:00{start_zone}")
                    };
                    let original: Planned = written.parse().unwrap();
                    let start_at = if move_start {
                        instant("2037-01-06T11:00:00Z")
                    } else {
                        original.start.at()
                    };
                    let end_at = original.end.map(|end| {
                        if !move_end {
                            end.end_instant()
                        } else if resized {
                            instant("2037-01-06T13:00:00Z")
                        } else {
                            end.end_instant()
                                + (start_at - original.start.at())
                                + if move_start {
                                    chrono::Duration::zero()
                                } else {
                                    chrono::Duration::hours(2)
                                }
                        }
                    });
                    let end_line = end_at.map_or_else(String::new, |at| {
                        if component == "VEVENT" {
                            format!("DTEND:{}\r\n", at.naive_utc().format("%Y%m%dT%H%M%SZ"))
                        } else {
                            // Legacy VTODO blocks use DURATION, never DUE.
                            format!("DURATION:PT{}S\r\n", (at - start_at).num_seconds())
                        }
                    });
                    let source = format!(
                        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:{component}\r\nUID:{id}\r\nSUMMARY:Rehearsal\r\nDTSTART:{}\r\n{end_line}END:{component}\r\nEND:VCALENDAR\r\n",
                        start_at.naive_utc().format("%Y%m%dT%H%M%SZ")
                    );
                    let plans = parse_ics(&source, Path::new("next/rehearsal.ics")).unwrap();
                    let charter = Charter {
                        actions: vec![Action {
                            id,
                            name: "Rehearsal".into(),
                            plan_id: Some(plans[0].plan.id),
                            planned: Some(original),
                            ..Default::default()
                        }],
                        ..Default::default()
                    };
                    let model = DomainModel {
                        objectives: vec![],
                        charters: vec![charter.clone()],
                    };
                    let mut store = PlansSyncStore::new(Path::new("/workspace/plans"));
                    store
                        .stamp(id, SCHEDULED_AT_FIELD, &Some(original.start.at()))
                        .unwrap();
                    store
                        .stamp(
                            id,
                            SCHEDULED_END_FIELD,
                            &original.end.map(|end| end.end_instant()),
                        )
                        .unwrap();
                    let report = plan_one_off_sync(&model, &store, &plans).unwrap();
                    assert!(report.imports.is_empty());
                    assert_eq!(report.entries.len(), 1);
                    assert_eq!(report.entries[0].action_id, id);
                    if move_start {
                        assert_eq!(
                            report.entries[0].scheduled_at,
                            Reconcile::TakeCalendar(Some(start_at))
                        );
                    }
                    let mut charter: MarkdownCharter = charter.into();
                    charter.plans = plans;
                    let actions_file = PathBuf::from("next.actions");
                    charter.actions_file = Some(actions_file.clone());
                    let location =
                        |path| ResourceLocation::workspace(WorkspacePath::new(path).unwrap());
                    let input = CalendarSyncPreparationInput {
                        workspace: Workspace::from_parts(
                            PathBuf::from("/workspace"),
                            None,
                            None,
                            id.to_string(),
                            vec![charter],
                        ),
                        store,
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
                        now: instant("2036-12-05T00:00:00Z"),
                        store_location: location("sync/plans.json"),
                        store_expected: ExpectedResource::Missing,
                    };
                    let (batch, _) = prepare_sync(input, &report).unwrap();
                    let text = batch
                        .effects()
                        .iter()
                        .find_map(|effect| match effect {
                            Effect::Write { path, bytes }
                                if path == &location("charters/next.actions") =>
                            {
                                Some(std::str::from_utf8(bytes).unwrap())
                            }
                            _ => None,
                        })
                        .expect("calendar move writes the existing Action");
                    let actions = parse_actions(text).unwrap();
                    assert_eq!(actions.len(), 1, "{text}");
                    assert_eq!(actions[0].id, id);
                    let moved = actions[0].planned.unwrap();
                    assert_eq!(
                        moved.start.offset, original.start.offset,
                        "{component}: {written} -> {text}"
                    );
                    assert_eq!(moved.start.at(), start_at, "{text}");
                    assert_eq!(
                        moved.end.map(|end| end.offset),
                        original.end.map(|end| end.offset),
                        "{text}"
                    );
                    assert_eq!(moved.end.map(|end| end.end_instant()), end_at, "{text}");
                }
            }
        }
    }

    #[test]
    fn utc_schedule_moves_keep_both_ends_utc() {
        check_moves("Z", "Z");
    }

    #[test]
    fn fixed_offset_schedule_moves_keep_each_ends_offset() {
        check_moves("+05:30", "-07:00");
    }

    #[test]
    fn floating_schedule_moves_keep_both_ends_floating() {
        check_moves("", "");
    }
}
