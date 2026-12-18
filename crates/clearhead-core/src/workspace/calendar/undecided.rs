//! What calendar sync left for a person to decide, as doctor findings.
//!
//! The merge bases that tell a conflict from an edit still waiting for sync are
//! machine-local. Each sync therefore records the items it left undecided beside
//! its bases, and doctor compares only those: a machine that does not sync
//! records none, so it never mistakes an unsynced edit for a conflict.

use std::collections::BTreeSet;
use std::fmt::Display;
use std::path::PathBuf;

use chrono::{DateTime, Local};
use serde::Serialize;
use serde_json::{Value, json};
use uuid::Uuid;

use super::habit_series::{HabitSeriesEntry, SeriesBlock, SeriesExceptions};
use super::kind_change::{KindChange, KindDirection};
use super::reconcile::{OutcomeKind, Reconcile, SyncEntry, SyncReport};
use crate::workspace::MarkdownCharter;
use crate::workspace::store::Finding;

/// What the last sync here left undecided, and a fresh comparison of the two
/// sides, which says whether each item still is.
#[derive(Clone, Debug)]
pub struct CalendarUndecided {
    /// Empty only when the record itself could not be read.
    pub items: BTreeSet<Uuid>,
    /// The read-only sync plan, or why the host could not make one.
    pub comparison: Result<SyncReport, String>,
}

/// One item a person must decide, as data: what differs and the commands
/// that settle it. A client chooses from this, never from the message.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct CalendarDecision {
    /// The Action or Habit.
    pub id: Uuid,
    pub name: String,
    pub fields: Vec<Disagreement>,
    pub choices: Vec<Choice>,
}

/// One field's value here and on the calendar; `null` is no value.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct Disagreement {
    pub field: &'static str,
    pub here: Value,
    pub calendar: Value,
    /// Both values as one line of text, for a person.
    #[serde(skip)]
    pub shown: String,
}

/// One answer, named as the CLI names it, and the argv that gives it.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct Choice {
    pub choice: &'static str,
    pub command: Vec<String>,
}

impl Choice {
    fn new(choice: &'static str, flags: &[&str], id: Uuid) -> Self {
        let command = ["clearhead", "sync", "calendar"]
            .iter()
            .chain(flags)
            .map(|part| part.to_string())
            .chain([format!("#{id}")])
            .collect();
        Self { choice, command }
    }
}

impl SyncReport {
    /// Each Action or Habit this sync leaves in conflict, as a decision.
    pub fn conflict_decisions(&self) -> Vec<CalendarDecision> {
        let one_offs = self
            .entries
            .iter()
            .filter(|entry| conflicts(entry))
            .map(|entry| conflict(entry.action_id, &entry.name, one_off_fields(entry)));
        let series = self
            .habit_series
            .iter()
            .filter(|entry| series_conflicts(entry))
            .map(|entry| conflict(entry.target_id(), &entry.name, series_fields(entry)));
        one_offs.chain(series).collect()
    }

    /// The Actions and Habits this sync leaves for a person to decide.
    pub fn undecided(&self) -> BTreeSet<Uuid> {
        let one_offs = self.entries.iter().filter(|e| conflicts(e));
        let series = self.habit_series.iter().filter(|e| series_conflicts(e));
        one_offs
            .map(|entry| entry.action_id)
            .chain(series.map(HabitSeriesEntry::target_id))
            .chain(self.kind_changes.iter().map(|change| change.id))
            .collect()
    }
}

/// One warning per item still undecided, with the commands that decide it.
pub fn undecided_findings(
    undecided: &CalendarUndecided,
    charters: &[MarkdownCharter],
) -> Vec<Finding> {
    let report = match &undecided.comparison {
        Ok(report) => report,
        Err(error) => {
            return vec![Finding::warning(
                "calendar-not-compared",
                "sync/plans.json",
                match undecided.items.len() {
                    0 => format!(
                        "cannot tell what the last calendar sync here left undecided: {error}"
                    ),
                    left => format!(
                        "the last calendar sync here left {left} item(s) undecided, and they cannot be compared now: {error}"
                    ),
                },
            )];
        }
    };
    let conflicts = report
        .conflict_decisions()
        .into_iter()
        .filter(|decision| undecided.items.contains(&decision.id))
        .map(|decision| conflict_finding(decision, charters));
    let kind_changes = report
        .kind_changes
        .iter()
        .filter(|change| undecided.items.contains(&change.id))
        .map(|change| kind_change(change, charters));
    conflicts.chain(kind_changes).collect()
}

fn conflict(id: Uuid, name: &str, fields: Vec<Disagreement>) -> CalendarDecision {
    CalendarDecision {
        id,
        name: name.to_string(),
        fields,
        choices: vec![
            Choice::new("action", &["--conflict", "action", "--action"], id),
            Choice::new("calendar", &["--conflict", "calendar", "--action"], id),
        ],
    }
}

fn conflict_finding(decision: CalendarDecision, charters: &[MarkdownCharter]) -> Finding {
    let CalendarDecision { id, name, .. } = &decision;
    let lines: Vec<&str> = decision.fields.iter().map(|f| f.shown.as_str()).collect();
    let mut finding = Finding::warning(
        "calendar-conflict",
        source_file(charters, *id),
        format!(
            "'{name}' and its calendar event disagree; sync leaves both as they are until you choose\n{}\nkeep the values here: clearhead sync calendar --conflict action --action '#{id}'\ntake the calendar's: clearhead sync calendar --conflict calendar --action '#{id}'",
            lines.join("\n")
        ),
    );
    finding.decision = Some(decision);
    finding
}

fn kind_change(change: &KindChange, charters: &[MarkdownCharter]) -> Finding {
    let KindChange {
        id,
        name,
        direction,
        block,
        ..
    } = change;
    let mut finding = Finding::warning(
        "calendar-kind-change",
        source_file(charters, *id),
        format!(
            "the calendar made '{name}' {direction}, now {block}; nothing changes until you answer\nsee its effects: clearhead sync calendar --dry-run\naccept it: clearhead sync calendar --accept '#{id}'\nrestore the event: clearhead sync calendar --revert '#{id}'"
        ),
    );
    let (here, calendar) = match direction {
        KindDirection::OneOffToRecurring => ("one-off", "recurring"),
        KindDirection::RecurringToOneOff => ("recurring", "one-off"),
    };
    finding.decision = Some(CalendarDecision {
        id: *id,
        name: name.clone(),
        fields: vec![Disagreement {
            field: "kind",
            here: json!(here),
            calendar: json!(calendar),
            shown: format!("kind: {here} here, {calendar} on the calendar"),
        }],
        choices: vec![
            Choice::new("accept", &["--accept"], *id),
            Choice::new("revert", &["--revert"], *id),
        ],
    });
    finding
}

fn conflicts(entry: &SyncEntry) -> bool {
    entry
        .outcomes()
        .iter()
        .any(|(_, outcome)| *outcome == OutcomeKind::Conflict)
}

fn series_conflicts(entry: &HabitSeriesEntry) -> bool {
    entry.outcomes().contains(&OutcomeKind::Conflict)
}

/// The file holding the Action or Habit `id`.
fn source_file(charters: &[MarkdownCharter], id: Uuid) -> PathBuf {
    charters
        .iter()
        .find_map(|charter| {
            if charter.actions.iter().any(|a| a.action.id == id) {
                charter.actions_file.clone()
            } else if charter.habits.iter().any(|h| h.definition.id == id) {
                charter.habits_file.clone()
            } else {
                None
            }
        })
        .unwrap_or_else(|| PathBuf::from("<unknown>"))
}

fn one_off_fields(entry: &SyncEntry) -> Vec<Disagreement> {
    [
        field("start", &entry.scheduled_at, time),
        field("end", &entry.scheduled_end, time),
        field("state", &entry.state, |state| format!("[{state}]")),
        field("name", &entry.title, text),
        field("description", &entry.description, |d| or_none(d, text)),
        field("priority", &entry.priority, |p| or_none(p, u32::to_string)),
        field("contexts", &entry.contexts, |c| {
            or_none(c, |contexts| list(contexts.iter().map(|c| format!("+{c}"))))
        }),
    ]
    .into_iter()
    .flatten()
    .collect()
}

fn series_fields(entry: &HabitSeriesEntry) -> Vec<Disagreement> {
    [
        field("name", &entry.title, text),
        field("recurrence", &entry.recurrence, |rule| format!("R:{rule}")),
        field("description", &entry.description, |d| or_none(d, text)),
        field("block", &entry.block, block),
        field("exceptions", &entry.exceptions, exceptions),
    ]
    .into_iter()
    .flatten()
    .collect()
}

/// A conflicting field with both values; nothing for any other outcome.
fn field<T: Serialize>(
    name: &'static str,
    outcome: &Reconcile<T>,
    show: impl Fn(&T) -> String,
) -> Option<Disagreement> {
    let Reconcile::Conflict { action, calendar } = outcome else {
        return None;
    };
    Some(Disagreement {
        field: name,
        here: json!(action),
        calendar: json!(calendar),
        shown: format!(
            "{name}: {} here, {} on the calendar",
            show(action),
            show(calendar)
        ),
    })
}

fn or_none<T>(value: &Option<T>, show: impl Fn(&T) -> String) -> String {
    value.as_ref().map_or_else(|| "none".into(), show)
}

/// Quoted and escaped, so any text stays on its finding's line.
fn text(value: &String) -> String {
    format!("{value:?}")
}

fn time(value: &Option<DateTime<Local>>) -> String {
    or_none(value, |time| time.format("%Y-%m-%dT%H:%M").to_string())
}

fn block(value: &SeriesBlock) -> String {
    format!("@{} ({})", value.planned, value.frame)
}

fn exceptions(value: &SeriesExceptions) -> String {
    list(value.exdate.iter().chain(&value.rdate))
}

fn list(values: impl Iterator<Item = impl Display>) -> String {
    let shown: Vec<String> = values.map(|value| value.to_string()).collect();
    if shown.is_empty() {
        "none".into()
    } else {
        shown.join(" ")
    }
}
