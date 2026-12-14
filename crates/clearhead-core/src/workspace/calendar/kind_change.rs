//! Calendar kind changes (`process.md`, Kind changes and identity): a linked
//! one-off whose event became recurring, or a Habit whose event lost its
//! recurrence. Sync proposes each with the effects a person must review, and
//! applies none until it is answered.

use std::fmt;

use icalendar::{Calendar, Component, Event};
use uuid::Uuid;

use crate::domain::{Action, ActionState, Habit, collect_subtree_ids};
use crate::reference::ReferenceEntity;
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
