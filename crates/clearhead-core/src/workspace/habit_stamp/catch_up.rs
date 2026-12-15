use std::collections::HashSet;

use chrono::{DateTime, FixedOffset};
use uuid::Uuid;

use crate::domain::habit_recurrence::HabitSchedule;
use crate::domain::habit_slots::{NativeSlot, SlotKey, occurrence_id};
use crate::domain::time::Bound;
use crate::workspace::{WorkspaceError, predecessors::PredecessorScope};

use super::{AliasClaims, PreparedStamp, StampSource, StampedOccurrence, prepare_stamp};

pub struct CatchUpInput<'a> {
    pub source: StampSource<'a>,
    pub habit_id: Uuid,
    pub named_template: Option<StampSource<'a>>,
    pub scope: &'a PredecessorScope,
    pub charter_id: Option<Uuid>,
    /// IDs observed in both live Actions and archive history. The host can
    /// also derive occurrence IDs from recorded native lineage.
    pub occupied: &'a HashSet<Uuid>,
    pub excluded: &'a HashSet<SlotKey>,
    /// Maximum number of complete occurrence trees to stage.
    pub budget: usize,
}

impl<'a> CatchUpInput<'a> {
    fn prepare(&self) -> Result<Option<PreparedStamp<'a>>, WorkspaceError> {
        prepare_stamp(
            self.source,
            self.habit_id,
            self.named_template,
            self.scope,
            self.charter_id,
        )
    }
}

#[derive(Debug, Default)]
pub struct CatchUpBatch {
    pub occurrences: Vec<StampedOccurrence>,
    /// At least one additional eligible slot was observed beyond the budget.
    pub has_backlog: bool,
}

/// Plan a bounded batch from an ordered enumeration of arrived original slots.
/// The recurrence iterator supplies the time cutoff; this function applies
/// exclusions and identity checks without touching storage. Resume by replaying
/// the same enumeration against newly observed IDs, not a mutable cursor.
pub fn plan_catch_up(
    input: CatchUpInput<'_>,
    arrived_slots: impl IntoIterator<Item = Result<NativeSlot, WorkspaceError>>,
) -> Result<CatchUpBatch, WorkspaceError> {
    let Some(stamp) = input.prepare()? else {
        return Ok(CatchUpBatch::default());
    };
    select_batch(&input, &stamp, arrived_slots)
}

/// Compute arrivals from the Habit's schedule in its series frame. The
/// explicit clock's wall date/time is used only for DATE and floating cutoffs.
pub fn plan_habit_catch_up(
    input: CatchUpInput<'_>,
    schedule: &HabitSchedule,
    now: &DateTime<FixedOffset>,
) -> Result<CatchUpBatch, WorkspaceError> {
    let Some(stamp) = input.prepare()? else {
        return Ok(CatchUpBatch::default());
    };
    let from_source = |error: String| {
        WorkspaceError::Actions(stamp.source.message(
            stamp.source.range(input.habit_id),
            "slot-time",
            &error,
        ))
    };
    let slots = schedule
        .slots(now)
        .map_err(from_source)?
        .take_while(|(arrived, _)| *arrived)
        .map(|(_, slot)| slot.map_err(from_source));
    select_batch(&input, &stamp, slots)
}

/// A Habit's schedule from its `@` anchor and `R:` rule plus the series
/// frame, EXDATE and RDATE the calendar recorded in its sidecar facts.
pub fn habit_schedule(
    anchor: Bound,
    rule: &str,
    habits: Option<&serde_json::Value>,
    habit_id: Uuid,
) -> Result<HabitSchedule, String> {
    #[derive(Default, serde::Deserialize)]
    struct CalendarFacts {
        frame: Option<String>,
        #[serde(default)]
        exdate: Vec<String>,
        #[serde(default)]
        rdate: Vec<String>,
    }
    let facts = match habits {
        Some(habits) => match habits
            .as_object()
            .ok_or("invalid habits sidecar: expected an object")?
            .get(&habit_id.to_string())
        {
            Some(facts) => serde_json::from_value(facts.clone())
                .map_err(|error| format!("invalid Habit sidecar: {error}"))?,
            None => CalendarFacts::default(),
        },
        None => CalendarFacts::default(),
    };
    HabitSchedule::new(
        anchor,
        rule,
        facts.frame.as_deref(),
        &facts.exdate,
        &facts.rdate,
    )
}

fn select_batch(
    input: &CatchUpInput<'_>,
    stamp: &PreparedStamp<'_>,
    arrived_slots: impl IntoIterator<Item = Result<NativeSlot, WorkspaceError>>,
) -> Result<CatchUpBatch, WorkspaceError> {
    let mut batch = CatchUpBatch::default();
    let mut staged = HashSet::new();
    let mut selected = HashSet::new();
    let mut aliases = AliasClaims::new(input.scope);
    for slot in arrived_slots {
        let slot = slot?;
        let root = occurrence_id(input.habit_id, &slot.key);
        if input.excluded.contains(&slot.key)
            || input.occupied.contains(&root)
            || selected.contains(&root)
        {
            continue;
        }
        if batch.occurrences.len() == input.budget {
            batch.has_backlog = true;
            break;
        }
        let occurrence = stamp.at(&slot, &mut aliases)?;
        occurrence.require_absent(|id| input.occupied.contains(&id) || staged.contains(&id))?;
        selected.insert(root);
        staged.extend(occurrence.actions().iter().map(|action| action.id));
        batch.occurrences.push(occurrence);
    }
    Ok(batch)
}
