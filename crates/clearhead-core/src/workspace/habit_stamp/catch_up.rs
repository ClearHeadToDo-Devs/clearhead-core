use std::collections::{HashMap, HashSet};

use chrono::{DateTime, FixedOffset};
use uuid::Uuid;

use crate::domain::habit_recurrence::HabitSchedule;
use crate::domain::habit_slots::{NativeSlot, SlotKey, occurrence_id};
use crate::domain::time::{Bound, Precision};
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
/// A slot in `moved` arrives at its moved start instead, earlier or later than
/// the slot (specification `process.md`, Habits).
pub fn plan_habit_catch_up(
    input: CatchUpInput<'_>,
    schedule: &HabitSchedule,
    moved: &HashMap<SlotKey, Bound>,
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
    let started: HashMap<&SlotKey, bool> = moved
        .iter()
        .map(|(key, start)| (key, has_started(start, now)))
        .collect();
    // Slots moved earlier whose own time has not come: the walk past the
    // arrived slots goes on until it has met each. Only a slot of the set is
    // kept, so the walk ends.
    let mut early: HashSet<&SlotKey> = HashSet::new();
    for (key, arrived) in &started {
        if *arrived && schedule.contains(key).map_err(from_source)? {
            early.insert(*key);
        }
    }
    let mut all = schedule.slots(now).map_err(from_source)?;
    let slots = std::iter::from_fn(move || {
        loop {
            let (arrived, slot) = all.next()?;
            let slot = match slot {
                Ok(slot) => slot,
                Err(error) => return Some(Err(error)),
            };
            early.remove(&slot.key);
            if started.get(&slot.key).copied().unwrap_or(arrived) {
                return Some(Ok(slot));
            }
            if !arrived && early.is_empty() {
                return None;
            }
        }
    })
    .map(|slot| slot.map_err(from_source));
    select_batch(&input, &stamp, slots)
}

/// Whether a start has come by `now`: a date by its day, a time without a
/// zone by the clock's wall time, a zoned time (an offset or a zone named in
/// its text) by its instant.
fn has_started(start: &Bound, now: &DateTime<FixedOffset>) -> bool {
    if start.zone.is_some() && start.precision != Precision::Day {
        return start.at_in(&chrono::Utc).naive_utc() <= now.naive_utc();
    }
    match (start.precision, start.offset) {
        (Precision::Day, _) => start.local.date() <= now.date_naive(),
        (_, Some(offset)) => start
            .local
            .checked_sub_offset(offset)
            .is_some_and(|utc| utc <= now.naive_utc()),
        (_, None) => start.local <= now.naive_local(),
    }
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

#[cfg(test)]
mod tests {
    use super::*;

    /// A time with a zone in its text has begun at its instant, not when the
    /// host's clock shows the same wall time (Decision 81).
    #[test]
    fn a_zoned_start_has_begun_at_its_instant_not_the_hosts_wall_time() {
        let start: Bound = "2027-03-10T09:00[America/Los_Angeles]".parse().unwrap();
        // 12:00 in Berlin is 11:00Z, six hours before 17:00Z.
        let before = DateTime::parse_from_rfc3339("2027-03-10T12:00:00+01:00").unwrap();
        assert!(!has_started(&start, &before));
        let after = DateTime::parse_from_rfc3339("2027-03-10T18:30:00+01:00").unwrap();
        assert!(has_started(&start, &after));
    }
}
