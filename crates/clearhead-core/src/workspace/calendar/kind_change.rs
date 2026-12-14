//! Calendar kind changes (`process.md`, Kind changes and identity): a linked
//! one-off whose event became recurring, or a Habit whose event lost its
//! recurrence. Sync proposes each with the effects a person must review, and
//! applies none until it is answered.

use std::collections::HashMap;
use std::fmt;
use std::path::PathBuf;

use icalendar::{Calendar, Component, Event};
use uuid::Uuid;

use crate::PlanComponentKind;
use crate::domain::habit_recurrence::HabitSchedule;
use crate::domain::habit_slots::{SlotKey, occurrence_id};
use crate::domain::{Action, ActionState, Habit, collect_subtree_ids};
use crate::reference::{ReferenceEntity, ReferenceSelection, select_argument_reference};
use crate::workspace::Workspace;
use crate::workspace::resource::ResourceLocation;

use super::habit_fields::SeriesBlock;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KindDirection {
    OneOffToRecurring,
    RecurringToOneOff,
}

impl fmt::Display for KindDirection {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::OneOffToRecurring => "one-off → recurring",
            Self::RecurringToOneOff => "recurring → one-off",
        })
    }
}

/// One proposed kind change and what accepting it would affect.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KindChange {
    /// The one-off Action, or the Habit, whose event changed kind.
    pub id: Uuid,
    pub name: String,
    pub direction: KindDirection,
    pub location: ResourceLocation,
    /// The resulting block as actions text: `@block`, and `R:rule` when
    /// made recurring.
    pub block: String,
    pub state: ActionState,
    pub priority: Option<u32>,
    pub contexts: Vec<String>,
    /// Child Actions, or a Habit's template steps.
    pub children: Vec<(Uuid, String)>,
    /// Actions waiting on it.
    pub waiting: Vec<(Uuid, String)>,
    /// A Habit's open occurrences, oldest first: the newest becomes the
    /// one-off Action, the others stay open.
    pub open_occurrences: Vec<Uuid>,
}

impl ReferenceEntity for KindChange {
    fn reference_id(&self) -> Uuid {
        self.id
    }

    fn reference_alias(&self) -> Option<&str> {
        None
    }
}

/// A linked one-off Action whose event now carries a recurrence.
pub(super) fn one_off_made_recurring(
    workspace: &Workspace,
    action: &Action,
    location: &ResourceLocation,
    calendar: &Calendar,
    event: &Event,
) -> KindChange {
    let rule = event.property_value("RRULE").unwrap_or_default().trim();
    let children = workspace
        .charters
        .iter()
        .find(|charter| charter.actions.iter().any(|a| a.action.id == action.id))
        .map(|charter| {
            let actions: Vec<Action> = charter.actions.iter().map(|a| a.action.clone()).collect();
            collect_subtree_ids(&actions, action.id)
                .into_iter()
                .skip(1)
                .filter_map(|id| actions.iter().find(|a| a.id == id))
                .map(|a| (a.id, a.name.clone()))
                .collect()
        })
        .unwrap_or_default();
    KindChange {
        id: action.id,
        name: action.name.clone(),
        direction: KindDirection::OneOffToRecurring,
        location: location.clone(),
        block: format!("{} R:{rule}", block(calendar, event)),
        state: action.state,
        priority: action.priority,
        contexts: action.contexts.clone().unwrap_or_default(),
        children,
        waiting: waiting_on(workspace, action.id),
        open_occurrences: Vec::new(),
    }
}

/// A Habit whose event no longer carries a recurrence.
pub(super) fn habit_made_one_off(
    workspace: &Workspace,
    habit: &Habit,
    location: &ResourceLocation,
    calendar: &Calendar,
    event: &Event,
) -> KindChange {
    let root = &habit.definition;
    let mut open: Vec<&Action> = workspace
        .charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .map(|a| &a.action)
        .filter(|a| {
            !a.state.is_terminal()
                && a.native_occurrence
                    .as_ref()
                    .is_some_and(|o| o.habit_id == root.id)
        })
        .collect();
    // Slot keys of one series share its frame, so they sort in time order.
    open.sort_by_key(|a| {
        a.native_occurrence
            .as_ref()
            .map(|o| o.occurrence_key.clone())
    });
    KindChange {
        id: root.id,
        name: root.name.clone(),
        direction: KindDirection::RecurringToOneOff,
        location: location.clone(),
        block: block(calendar, event),
        state: root.state,
        priority: root.priority,
        contexts: root.contexts.clone().unwrap_or_default(),
        children: habit
            .children
            .iter()
            .map(|a| (a.id, a.name.clone()))
            .collect(),
        waiting: waiting_on(workspace, root.id),
        open_occurrences: open.iter().map(|a| a.id).collect(),
    }
}

fn block(calendar: &Calendar, event: &Event) -> String {
    match SeriesBlock::peer(calendar, event) {
        Ok(block) => format!("@{}", block.planned),
        Err(error) => format!("(unreadable block: {error})"),
    }
}

fn waiting_on(workspace: &Workspace, id: Uuid) -> Vec<(Uuid, String)> {
    workspace
        .charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .map(|a| &a.action)
        .filter(|a| a.depends_on().contains(&id))
        .map(|a| (a.id, a.name.clone()))
        .collect()
}

/// A person's answers to kind-change proposals, each naming a proposal by
/// `#<uuid or prefix>` or `urn:uuid:<uuid>`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct KindAnswers {
    pub accept: Vec<String>,
    pub revert: Vec<String>,
    /// Accept every one-off made recurring that no answer names.
    pub accept_all: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KindAnswer {
    Accept,
    Revert,
}

impl KindAnswers {
    /// The answer for each proposal named or covered by `accept_all`. Only
    /// one-off → recurring can be answered yet; `accept_all` leaves the
    /// other direction deferred.
    pub(super) fn resolve(
        &self,
        proposals: &[KindChange],
    ) -> Result<HashMap<Uuid, KindAnswer>, String> {
        let mut answers = HashMap::new();
        for (queries, answer) in [
            (&self.accept, KindAnswer::Accept),
            (&self.revert, KindAnswer::Revert),
        ] {
            for query in queries {
                let change = select(proposals, query)?;
                if change.direction == KindDirection::RecurringToOneOff {
                    return Err(format!(
                        "answering a recurring → one-off kind change is not yet supported: {} #{}",
                        change.name, change.id
                    ));
                }
                if answers
                    .insert(change.id, answer)
                    .is_some_and(|previous| previous != answer)
                {
                    return Err(format!(
                        "kind change #{} is both accepted and reverted",
                        change.id
                    ));
                }
            }
        }
        if self.accept_all {
            for change in proposals
                .iter()
                .filter(|c| c.direction == KindDirection::OneOffToRecurring)
            {
                answers.entry(change.id).or_insert(KindAnswer::Accept);
            }
        }
        Ok(answers)
    }
}

fn select<'a>(proposals: &'a [KindChange], query: &str) -> Result<&'a KindChange, String> {
    match select_argument_reference(proposals, query).map_err(|e| e.to_string())? {
        ReferenceSelection::Unique { index, .. } => Ok(&proposals[index]),
        ReferenceSelection::NotFound => Err(format!("no kind-change proposal matches '{query}'")),
        ReferenceSelection::Ambiguous { indices, .. } => Err(format!(
            "'{query}' matches more than one kind-change proposal: {}",
            indices
                .iter()
                .map(|&i| proposals[i].id.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        )),
    }
}

/// What accepting a one-off made recurring changes beside the new Habit:
/// the Action and its subtree leave `actions_file`, and Actions that waited
/// on it, in `retargeted` files, now wait on the first occurrence.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KindConversion {
    pub actions_file: PathBuf,
    pub removed: Vec<Uuid>,
    pub retargeted: Vec<PathBuf>,
}

/// The id of a new Habit's first occurrence: its first slot that no EXDATE
/// excludes, keyed as catch-up keys it, so the id is the one `apply habits`
/// will generate.
pub(super) fn first_occurrence(habit: &Habit, facts: &serde_json::Value) -> Result<Uuid, String> {
    let lines = |key| -> Vec<String> {
        facts
            .get(key)
            .and_then(|v| serde_json::from_value(v.clone()).ok())
            .unwrap_or_default()
    };
    let schedule = HabitSchedule::new(
        habit.definition.planned.ok_or("Habit has no block")?.start,
        &habit.recurrence_rule,
        facts.get("frame").and_then(|v| v.as_str()),
        &lines("exdate"),
        &lines("rdate"),
    )?;
    // Whether a slot has arrived does not matter here: any instant will do,
    // and Core never reads the clock.
    let any = chrono::DateTime::UNIX_EPOCH.fixed_offset();
    for (_, slot) in schedule.slots(&any)? {
        let key: SlotKey = slot?.key;
        if !schedule.excluded().contains(&key) {
            return Ok(occurrence_id(habit.definition.id, &key));
        }
    }
    Err("the recurrence has no slot".into())
}

/// The event as the one-off it was at the last sync: recurrence and its
/// overrides removed, fields rendered from the linked Action by the one-off
/// mirror writer. Other properties (alarms, extensions) stay.
pub(super) fn revert_to_one_off(
    source: &str,
    uid: &str,
    action: &Action,
) -> Result<String, String> {
    let mut calendar: Calendar = source.parse()?;
    calendar.components.retain(|component| {
        component
            .as_event()
            .is_none_or(|e| e.property_value("RECURRENCE-ID").is_none())
    });
    for event in calendar.events_mut() {
        for key in ["RRULE", "EXRULE", "RDATE", "EXDATE"] {
            event.remove_property(key);
            event.remove_multi_property(key);
        }
    }
    use super::reconcile::SyncField;
    super::reconcile::render_action_mirror(
        Some(&super::ics_write::write(calendar)),
        uid,
        action,
        &[
            SyncField::ScheduledAt,
            SyncField::ScheduledEnd,
            SyncField::Title,
            SyncField::Description,
        ],
        PlanComponentKind::VEvent,
    )
    .map_err(|e| e.to_string())
}
