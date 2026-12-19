use std::collections::{HashMap, HashSet};

use clearhead_core::domain::ActionState;
use clearhead_core::domain::habit_slots::{SlotFrame, canonical_slot, occurrence_id, step_id};
use clearhead_core::parse_document;
#[cfg(feature = "formatting")]
use clearhead_core::workspace::actions::{OutputFormat, format};
use clearhead_core::workspace::habit_stamp::{
    CatchUpInput, StampSource, StampedOccurrence, habit_schedule, plan_catch_up,
    plan_habit_catch_up,
};
use clearhead_core::workspace::predecessors::PredecessorScope;
use uuid::{Uuid, uuid};

const HABIT: Uuid = uuid!("00000000-0000-0000-0000-000000000001");
const STEP: Uuid = uuid!("00000000-0000-0000-0000-000000000002");
const SOURCE: &str = "charters/review.habits.actions";

#[test]
fn batches_resume_from_observed_ids_without_losing_missed_slots() {
    let doc = parse_document(&format!(
        "[ ] Review @2026-11-23 R:FREQ=DAILY #{HABIT}\n>[ ] Clear inbox #{STEP}\n"
    ))
    .unwrap();
    let slots: Vec<_> = ["2026-11-23", "2026-11-24", "2026-11-25", "2026-11-26"]
        .map(|date| canonical_slot(SlotFrame::Date, date).unwrap())
        .into();
    let id = |index: usize| occurrence_id(HABIT, &slots[index].key);
    let excluded = HashSet::from([slots[1].key.clone()]);
    let scope = PredecessorScope::default();
    let now = "2026-11-26T12:00:00-08:00".parse().unwrap();
    let schedule = schedule_of(&doc, "R:FREQ=DAILY", None).unwrap();
    let plan = |occupied: &HashSet<Uuid>, budget| {
        plan_habit_catch_up(
            CatchUpInput {
                source: StampSource::new(SOURCE, &doc),
                habit_id: HABIT,
                named_template: None,
                scope: &scope,
                charter_id: None,
                occupied,
                excluded: &excluded,
                budget,
            },
            &schedule,
            &HashMap::new(),
            &now,
        )
        .unwrap()
    };
    let source_ids = |source: &str| {
        parse_document(source)
            .unwrap()
            .actions
            .into_iter()
            .map(|action| action.id)
    };
    let delivered_ids = |tree: &StampedOccurrence| -> Vec<Uuid> {
        #[cfg(feature = "formatting")]
        {
            let source =
                format(&tree.actions().to_vec(), OutputFormat::Actions, None, None).unwrap();
            source_ids(&source).collect()
        }
        #[cfg(not(feature = "formatting"))]
        tree.actions().iter().map(|action| action.id).collect()
    };
    let archived = format!("[x] Review %2026-11-23 #{}\n", id(0));
    // Monday is archived. Tuesday was excluded. Only Wed/Thu should be new.
    let mut occupied: HashSet<_> = source_ids(&archived).collect();
    let zero = plan(&occupied, 0);
    assert!(zero.occurrences.is_empty() && zero.has_backlog);

    let first = plan(&occupied, 1);
    assert!(first.has_backlog);
    assert_eq!(first.occurrences[0].actions()[0].id, id(2));
    assert_eq!(first.occurrences[0].actions()[1].id, step_id(id(2), STEP));
    assert_eq!(
        first.occurrences[0].actions()[0].state,
        ActionState::NotStarted
    );
    // Crash before delivery: without the new durable IDs the same plan is safe.
    assert_eq!(first.occurrences, plan(&occupied, 1).occurrences);

    occupied.extend(delivered_ids(&first.occurrences[0]));
    let next = plan(&occupied, 1);
    assert!(!next.has_backlog);
    assert_eq!(next.occurrences[0].actions()[0].id, id(3));
    occupied.extend(delivered_ids(&next.occurrences[0]));
    let retry = plan(&occupied, 1);
    assert!(retry.occurrences.is_empty() && !retry.has_backlog);
}

#[test]
fn date_floating_and_offset_rules_only_stage_arrived_slots() {
    let now = "2026-11-25T08:45:00-08:00"
        .parse::<chrono::DateTime<chrono::FixedOffset>>()
        .unwrap();
    for (spec, expected) in [
        (
            "@2026-11-23 R:FREQ=DAILY;COUNT=5",
            vec!["D:2026-11-23", "D:2026-11-24", "D:2026-11-25"],
        ),
        (
            "@2026-11-23T09:00 R:FREQ=DAILY;UNTIL=20261125T090000",
            vec!["F:2026-11-23T09:00:00", "F:2026-11-24T09:00:00"],
        ),
        (
            "@2026-11-23T09:00+05:30 R:FREQ=DAILY;UNTIL=20261124T033000Z",
            vec!["U:2026-11-23T03:30:00Z", "U:2026-11-24T03:30:00Z"],
        ),
    ] {
        let doc = parse_document(&format!("[ ] Review {spec} #{HABIT}\n")).unwrap();
        let batch = plan_habit_catch_up(
            CatchUpInput {
                source: StampSource::new(SOURCE, &doc),
                habit_id: HABIT,
                named_template: None,
                scope: &PredecessorScope::default(),
                charter_id: None,
                occupied: &HashSet::new(),
                excluded: &HashSet::new(),
                budget: 10,
            },
            &schedule_of(&doc, spec, None).unwrap(),
            &HashMap::new(),
            &now,
        )
        .unwrap();
        let slots: Vec<_> = batch
            .occurrences
            .iter()
            .map(|tree| {
                tree.actions()[0]
                    .native_occurrence
                    .as_ref()
                    .unwrap()
                    .occurrence_key
                    .as_str()
            })
            .collect();
        assert_eq!(slots, expected, "{spec}");
        assert!(!batch.has_backlog, "{spec}");
    }
}

#[test]
fn duplicate_recurrence_inputs_do_not_fill_the_batch_or_claim_backlog() {
    let doc = parse_document(&format!("[ ] Review @2026-11-23 R:FREQ=DAILY #{HABIT}\n")).unwrap();
    let slot = canonical_slot(SlotFrame::Date, "2026-11-23").unwrap();
    let result = plan_catch_up(
        CatchUpInput {
            source: StampSource::new(SOURCE, &doc),
            habit_id: HABIT,
            named_template: None,
            scope: &PredecessorScope::default(),
            charter_id: None,
            occupied: &HashSet::new(),
            excluded: &HashSet::new(),
            budget: 1,
        },
        [Ok(slot.clone()), Ok(slot)],
    )
    .unwrap();
    assert_eq!(result.occurrences.len(), 1);
    assert!(!result.has_backlog);
}

#[test]
fn a_partly_present_tree_is_not_mistaken_for_an_archived_occurrence() {
    let doc = parse_document(&format!(
        "[ ] Review @2026-11-23 R:FREQ=DAILY #{HABIT}\n>[ ] Clear inbox #{STEP}\n"
    ))
    .unwrap();
    let slot = canonical_slot(SlotFrame::Date, "2026-11-23").unwrap();
    let orphan = step_id(occurrence_id(HABIT, &slot.key), STEP);
    let error = plan_catch_up(
        CatchUpInput {
            source: StampSource::new(SOURCE, &doc),
            habit_id: HABIT,
            named_template: None,
            scope: &PredecessorScope::default(),
            charter_id: None,
            occupied: &HashSet::from([orphan]),
            excluded: &HashSet::new(),
            budget: 1,
        },
        [Ok(slot)],
    )
    .unwrap_err();
    assert!(error.to_string().contains(&orphan.to_string()));
}

/// The schedule for `doc`'s Habit: its anchor, the `R:` token in `spec`, and
/// optional calendar facts as the sidecar records them.
fn schedule_of(
    doc: &clearhead_core::workspace::actions::ParsedDocument,
    spec: &str,
    facts: Option<serde_json::Value>,
) -> Result<clearhead_core::domain::habit_recurrence::HabitSchedule, String> {
    let rule = spec
        .split_whitespace()
        .find_map(|token| token.strip_prefix("R:"))
        .expect("spec has R:");
    let habits = facts.map(|facts| serde_json::json!({ HABIT.to_string(): facts }));
    habit_schedule(
        doc.actions[0].planned.expect("anchored").start,
        rule,
        habits.as_ref(),
        HABIT,
    )
}

/// Canonical keys catch-up stages for `spec` with `facts` by `now`.
fn staged_keys(spec: &str, facts: serde_json::Value, now: &str) -> Result<Vec<String>, String> {
    let doc = parse_document(&format!("[ ] Review {spec} #{HABIT}\n")).unwrap();
    let schedule = schedule_of(&doc, spec, Some(facts))?;
    let batch = plan_habit_catch_up(
        CatchUpInput {
            source: StampSource::new(SOURCE, &doc),
            habit_id: HABIT,
            named_template: None,
            scope: &PredecessorScope::default(),
            charter_id: None,
            occupied: &HashSet::new(),
            excluded: schedule.excluded(),
            budget: 10,
        },
        &schedule,
        &HashMap::new(),
        &now.parse().unwrap(),
    )
    .map_err(|error| error.to_string())?;
    Ok(batch
        .occurrences
        .iter()
        .map(|tree| {
            let lineage = tree.actions()[0].native_occurrence.as_ref().unwrap();
            lineage.occurrence_key.as_str().to_owned()
        })
        .collect())
}

#[test]
fn an_iana_series_keys_its_slots_in_its_zone_across_daylight_saving() {
    let zone = serde_json::json!({ "frame": "America/Los_Angeles" });
    // The fold slot takes its first occurrence (ics_schedule_spec.md example).
    assert_eq!(
        staged_keys(
            "@2026-10-31T01:30-07:00 R:FREQ=DAILY;COUNT=3",
            zone.clone(),
            "2027-01-01T00:00:00Z"
        )
        .unwrap(),
        [
            "U:2026-10-31T08:30:00Z",
            "U:2026-11-01T08:30:00Z",
            "U:2026-11-02T09:30:00Z"
        ]
    );
    // The gap slot takes the offset before the gap (same example).
    assert_eq!(
        staged_keys(
            "@2026-03-07T02:30-08:00 R:FREQ=DAILY;COUNT=3",
            zone,
            "2027-01-01T00:00:00Z"
        )
        .unwrap(),
        [
            "U:2026-03-07T10:30:00Z",
            "U:2026-03-08T10:30:00Z",
            "U:2026-03-09T09:30:00Z"
        ]
    );
}

#[test]
fn calendar_rdates_add_and_exdates_remove_slots_in_the_series_zone() {
    let facts = serde_json::json!({
        "frame": "America/Los_Angeles",
        "exdate": ["EXDATE;TZID=America/Los_Angeles:20261110T090000"],
        "rdate": ["RDATE:20261115T170000Z"],
    });
    let spec = "@2026-11-09T09:00-08:00 R:FREQ=DAILY;COUNT=3";
    assert_eq!(
        staged_keys(spec, facts.clone(), "2027-01-01T00:00:00Z").unwrap(),
        [
            "U:2026-11-09T17:00:00Z",
            "U:2026-11-11T17:00:00Z",
            "U:2026-11-15T17:00:00Z"
        ]
    );
    // Arrival is the slot's instant in the series zone, not the device's.
    assert_eq!(
        staged_keys(spec, facts, "2026-11-11T16:59:59Z").unwrap(),
        ["U:2026-11-09T17:00:00Z"]
    );
}

#[test]
fn a_zoned_until_is_read_as_utc() {
    assert_eq!(
        staged_keys(
            "@2026-11-09T09:00-08:00 R:FREQ=DAILY;UNTIL=20261110T170000Z",
            serde_json::json!({ "frame": "America/Los_Angeles" }),
            "2027-01-01T00:00:00Z",
        )
        .unwrap(),
        ["U:2026-11-09T17:00:00Z", "U:2026-11-10T17:00:00Z"]
    );
}

#[test]
fn a_pulled_fixed_offset_frame_is_the_anchors_own_offset() {
    let facts = serde_json::json!({
        "frame": "ClearHead-UTC+0530",
        "exdate": ["EXDATE;TZID=ClearHead-UTC+0530:20261124T090000"],
    });
    assert_eq!(
        staged_keys(
            "@2026-11-23T09:00+05:30 R:FREQ=DAILY;COUNT=3",
            facts,
            "2027-01-01T00:00:00Z"
        )
        .unwrap(),
        ["U:2026-11-23T03:30:00Z", "U:2026-11-25T03:30:00Z"]
    );
}

#[test]
fn a_schedule_the_series_frame_cannot_read_is_refused_with_its_reason() {
    let spec = "@2026-11-09T09:00-08:00 R:FREQ=DAILY;COUNT=3";
    let refused = |facts| staged_keys(spec, facts, "2027-01-01T00:00:00Z").unwrap_err();
    assert!(
        refused(serde_json::json!({ "frame": "Mars/Olympus" }))
            .contains("unsupported Habit time zone 'Mars/Olympus'")
    );
    assert!(
        refused(serde_json::json!({ "frame": "Asia/Kolkata" }))
            .contains("does not match its @ anchor")
    );
    assert!(
        refused(serde_json::json!({
            "frame": "America/Los_Angeles",
            "rdate": ["RDATE;VALUE=PERIOD:20261115T170000Z/PT1H"],
        }))
        .contains("unsupported value type")
    );
}

#[test]
fn an_occurrence_alias_takes_its_written_date_and_a_second_slot_that_day_goes_without() {
    // 21:00 in Los Angeles is 05:00Z the next day: the alias keeps the written date.
    let doc = parse_document(&format!(
        "[ ] Review =review @2026-11-23T09:00-08:00 R:FREQ=HOURLY;INTERVAL=12;COUNT=3 #{HABIT}\n"
    ))
    .unwrap();
    let batch = plan_habit_catch_up(
        CatchUpInput {
            source: StampSource::new(SOURCE, &doc),
            habit_id: HABIT,
            named_template: None,
            scope: &PredecessorScope::default(),
            charter_id: None,
            occupied: &HashSet::new(),
            excluded: &HashSet::new(),
            budget: 10,
        },
        &schedule_of(&doc, "R:FREQ=HOURLY;INTERVAL=12;COUNT=3", None).unwrap(),
        &HashMap::new(),
        &"2026-11-25T00:00:00-08:00".parse().unwrap(),
    )
    .unwrap();
    let aliases: Vec<_> = batch
        .occurrences
        .iter()
        .map(|occurrence| occurrence.actions()[0].alias.as_deref())
        .collect();
    assert_eq!(
        aliases,
        [Some("review-2026-11-23"), None, Some("review-2026-11-24")]
    );
}
