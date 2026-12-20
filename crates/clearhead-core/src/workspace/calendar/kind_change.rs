//! Calendar kind changes (`process.md`, Kind changes and identity): a linked
//! one-off whose event became recurring, or a Habit whose event lost its
//! recurrence. Sync proposes each with the effects a person must review, and
//! applies none until it is answered.

use std::collections::{HashMap, HashSet};
use std::fmt;
use std::path::PathBuf;

use chrono::{DateTime, Utc};
use icalendar::{Calendar, CalendarComponent, Component, Event};
use uuid::Uuid;

use crate::PlanComponentKind;
use crate::domain::habit_recurrence::HabitSchedule;
use crate::domain::habit_slots::NativeSlot;
use crate::domain::time::{Bound, Planned, planned_end, with_planned_end, with_planned_start};
use crate::domain::{Action, ActionState, Habit, collect_subtree_ids};
use crate::reference::{ReferenceEntity, ReferenceSelection, select_argument_reference};
use crate::workspace::Workspace;
use crate::workspace::actions::SourcedAction;
use crate::workspace::resource::ResourceLocation;

use super::habit_fields::SeriesBlock;
use super::ics::plan_id_from_ics_uid;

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
    /// Its alias, so an answer can name it as other CLI references do.
    pub alias: Option<String>,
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
    /// The newest open occurrence's block now, as actions text, to set
    /// beside `block`: a client may leave the single event at the series
    /// start rather than at that occurrence.
    pub occurrence_block: Option<String>,
}

impl ReferenceEntity for KindChange {
    fn reference_id(&self) -> Uuid {
        self.id
    }

    fn reference_alias(&self) -> Option<&str> {
        self.alias.as_deref()
    }
}

/// A linked one-off Action whose event now carries a recurrence.
pub(super) fn one_off_made_recurring(
    workspace: &Workspace,
    action: &Action,
    location: &ResourceLocation,
    calendar: &Calendar,
    event: &Event,
    host: Option<&str>,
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
        alias: action.alias.clone(),
        name: action.name.clone(),
        direction: KindDirection::OneOffToRecurring,
        location: location.clone(),
        block: format!("{} R:{rule}", block(calendar, event, host)),
        state: action.state,
        priority: action.priority,
        contexts: action.contexts.clone().unwrap_or_default(),
        children,
        waiting: waiting_on(workspace, action.id),
        open_occurrences: Vec::new(),
        occurrence_block: None,
    }
}

/// A Habit whose event no longer carries a recurrence.
pub(super) fn habit_made_one_off(
    workspace: &Workspace,
    habit: &Habit,
    location: &ResourceLocation,
    calendar: &Calendar,
    event: &Event,
    host: Option<&str>,
) -> KindChange {
    let root = &habit.definition;
    let open = open_occurrences(workspace, root.id);
    let current = open.last().map_or(root.planned, |a| a.planned);
    let block = match SeriesBlock::peer(calendar, event, host) {
        Ok(block) => pulled(current, &block.planned).map_or_else(String::new, |p| format!("@{p}")),
        Err(error) => format!("(unreadable block: {error})"),
    };
    KindChange {
        id: root.id,
        alias: root.alias.clone(),
        name: root.name.clone(),
        direction: KindDirection::RecurringToOneOff,
        location: location.clone(),
        block,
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
        occurrence_block: open
            .last()
            .and_then(|a| a.planned)
            .map(|planned| format!("@{planned}")),
    }
}

/// A Habit's open occurrences, oldest first.
fn open_occurrences(workspace: &Workspace, habit_id: Uuid) -> Vec<&Action> {
    let mut open: Vec<&Action> = workspace
        .charters
        .iter()
        .flat_map(|charter| &charter.actions)
        .map(|a| &a.action)
        .filter(|a| {
            !a.state.is_terminal()
                && a.native_occurrence
                    .as_ref()
                    .is_some_and(|o| o.habit_id == habit_id)
        })
        .collect();
    // Slot keys of one series share its frame, so they sort in time order.
    open.sort_by_key(|a| {
        a.native_occurrence
            .as_ref()
            .map(|o| o.occurrence_key.clone())
    });
    open
}

/// The block a one-off pull of the event's block gives `current`: the
/// event's instants, in `current`'s written zone and precision.
fn pulled(current: Option<Planned>, event: &Planned) -> Option<Planned> {
    with_planned_end(
        with_planned_start(current, Some(event.start.at())),
        planned_end(Some(event)),
    )
}

fn block(calendar: &Calendar, event: &Event, host: Option<&str>) -> String {
    match SeriesBlock::peer(calendar, event, host) {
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
    /// Accept every proposal that no answer names.
    pub accept_all: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KindAnswer {
    Accept,
    Revert,
}

impl KindAnswers {
    /// The answer for each proposal named or covered by `accept_all`.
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
            for change in proposals {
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
/// the Action and its subtree leave `actions_file`, the first occurrence
/// takes their place there, and Actions that waited on the Action, in
/// `retargeted` files, now wait on that occurrence.
#[derive(Debug, Clone, PartialEq)]
pub struct KindConversion {
    pub actions_file: PathBuf,
    pub removed: Vec<Uuid>,
    pub retargeted: Vec<PathBuf>,
    /// The first occurrence's root, for its sidecar lineage and merge bases.
    /// None when it was not stamped (a closed Habit).
    pub occurrence: Option<Action>,
}

/// A new Habit's first slot that no EXDATE excludes, keyed as catch-up keys
/// it, so its occurrence id is the one `apply habits` would generate.
pub(super) fn first_slot(habit: &Habit, facts: &serde_json::Value) -> Result<NativeSlot, String> {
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
        let slot = slot?;
        if !schedule.excluded().contains(&slot.key) {
            return Ok(slot);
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
    host: Option<&str>,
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
        host,
    )
    .map_err(|e| e.to_string())
}

/// What accepting a Habit made one-off changed (`process.md`, Kind changes
/// and identity): the Habit ended, and `action_id` is now a one-off Action
/// linked to the event's UID.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HabitEnding {
    pub habit_id: Uuid,
    pub name: String,
    /// The newest open occurrence, or the Habit's own id when none was open.
    pub action_id: Uuid,
    pub uid: String,
    /// Relative to the charters directory, as the charter records them.
    pub habits_file: PathBuf,
    pub actions_file: PathBuf,
    /// When the Habit was completed. None when, with no open occurrence, its
    /// line moved to the actions file as the one-off instead.
    pub closed: Option<Bound>,
}

/// Accept a Habit whose event lost its recurrence, changing `workspace`.
///
/// With an open occurrence, the Habit is completed (`[x]` with `closed` as
/// its `%` date): `[x]` is "completed in total" and stops generation
/// (`process.md`, Habits), and the Habit was converted, not abandoned, as
/// Decision 56 reads a converted one-off. Cancelling would record a decision
/// nobody made. The newest open occurrence keeps its id and becomes the
/// one-off: its slot lineage goes, its block is the event's, and it is linked
/// to the event's UID. Older open occurrences stay as they are.
///
/// With none open, the Habit line and its template move to the actions file as
/// the one-off and its children, keeping their UUIDs, as a text kind change
/// moves them.
pub(super) fn end_habit(
    workspace: &mut Workspace,
    calendar: &Calendar,
    habit_id: Uuid,
    closed: Bound,
    host: Option<&str>,
) -> Result<HabitEnding, String> {
    let event = calendar
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .find(|e| e.property_value("RECURRENCE-ID").is_none())
        .ok_or("no event")?;
    let uid = event.get_uid().ok_or("the event has no UID")?.to_owned();
    let event_block = SeriesBlock::peer(calendar, event, host)?.planned;
    let plan_id = Some(plan_id_from_ics_uid(&uid));
    let (index, position) = workspace
        .charters
        .iter()
        .enumerate()
        .find_map(|(index, charter)| {
            charter
                .habits
                .iter()
                .position(|habit| habit.definition.id == habit_id)
                .map(|position| (index, position))
        })
        .ok_or("no Habit")?;
    let newest = open_occurrences(workspace, habit_id).last().map(|a| a.id);
    let charter = &mut workspace.charters[index];
    let habits_file = charter.habits_file.clone().ok_or("no habits file")?;
    let name = charter.habits[position].definition.name.clone();
    let Some(newest) = newest else {
        let actions_file = charter.actions_file.clone().ok_or("no actions file")?;
        let habit = charter.habits.remove(position);
        charter.habit_sources.remove(&habit_id);
        // The charter hint is hydrated on load, not written by the user.
        let root = Action {
            planned: pulled(habit.definition.planned, &event_block),
            plan_id,
            recurrence_rule: None,
            charter: None,
            ..habit.definition
        };
        let steps = habit.children.into_iter().map(|step| Action {
            charter: None,
            ..step
        });
        charter.actions.extend(
            std::iter::once(root)
                .chain(steps)
                .map(|action| SourcedAction {
                    action,
                    source_metadata: None,
                }),
        );
        return Ok(HabitEnding {
            habit_id,
            name,
            action_id: habit_id,
            uid,
            habits_file,
            actions_file,
            closed: None,
        });
    };
    let definition = &mut charter.habits[position].definition;
    definition.state = ActionState::Completed;
    definition.completed_at = Some(closed);
    let owner = workspace
        .charters
        .iter_mut()
        .find(|charter| charter.actions.iter().any(|a| a.action.id == newest))
        .ok_or("no occurrence")?;
    let actions_file = owner.actions_file.clone().ok_or("no actions file")?;
    let occurrence = owner
        .actions
        .iter_mut()
        .map(|a| &mut a.action)
        .find(|a| a.id == newest)
        .ok_or("no occurrence")?;
    occurrence.planned = pulled(occurrence.planned, &event_block);
    occurrence.plan_id = plan_id;
    occurrence.native_occurrence = None;
    Ok(HabitEnding {
        habit_id,
        name,
        action_id: newest,
        uid,
        habits_file,
        actions_file,
        closed: Some(closed),
    })
}

/// Put back each waiting move a client dropped with the recurrence, so the
/// series is as it was at the last sync (Decision 56). A move is matched by
/// the slot it names, so one the calendar still holds stays as it is.
fn restore_waiting_moves(
    calendar: &mut Calendar,
    habit: &Habit,
    metadata: Option<&serde_json::Value>,
) -> Result<(), String> {
    let host_zoned = super::habit_occurrences::host_zoned(habit);
    let view: &Calendar = calendar;
    let present: HashSet<String> = view
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .filter(|event| event.property_value("RECURRENCE-ID").is_some())
        .filter_map(|event| super::habit_occurrences::slot_key(view, event, host_zoned).ok())
        .map(|key| key.as_str().to_owned())
        .collect();
    let pending = super::habit_occurrences::pending_overrides(metadata, habit.definition.id)?;
    for (_, source) in pending
        .into_iter()
        .filter(|(key, _)| !present.contains(key))
    {
        let pending: Calendar = source.parse()?;
        for component in pending.components {
            let keep = match &component {
                CalendarComponent::Event(_) => true,
                CalendarComponent::Other(zone) if zone.component_kind() == "VTIMEZONE" => {
                    !calendar.components.iter().any(|c| {
                        matches!(c, CalendarComponent::Other(defined)
                            if defined.component_kind() == "VTIMEZONE"
                                && defined.property_value("TZID") == zone.property_value("TZID"))
                    })
                }
                _ => false,
            };
            if keep {
                calendar.components.push(component);
            }
        }
    }
    Ok(())
}

/// The event as the Habit's series again: the Habit master writer's
/// recurrence, block, exceptions, name and description on the event's master.
/// Its UID and other properties (alarms, extensions) stay, as do the
/// resource's other components.
pub(super) fn revert_to_habit(
    source: &str,
    habit: &Habit,
    metadata: Option<&serde_json::Value>,
    now: DateTime<Utc>,
    host: Option<&str>,
) -> Result<String, String> {
    let rendered = super::habit_projection::render_habit_master(habit, metadata, now, host)?;
    let series: Calendar = rendered.parse()?;
    let series = series
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .next()
        .ok_or("the Habit writer made no event")?;
    let mut calendar: Calendar = source.parse()?;
    let master = calendar
        .components
        .iter_mut()
        .find_map(|component| match component {
            CalendarComponent::Event(e) if e.property_value("RECURRENCE-ID").is_none() => Some(e),
            _ => None,
        })
        .ok_or("no event")?;
    for key in [
        "RRULE",
        "EXRULE",
        "RDATE",
        "EXDATE",
        "DTSTART",
        "DTEND",
        "DURATION",
        "SUMMARY",
        "DESCRIPTION",
    ] {
        master.remove_property(key);
        master.remove_multi_property(key);
    }
    for (key, property) in series.properties() {
        if key != "UID" && key != "DTSTAMP" {
            master.append_property(property.clone());
        }
    }
    for property in series.multi_properties().values().flatten() {
        master.append_multi_property(property.clone());
    }
    restore_waiting_moves(&mut calendar, habit, metadata)?;
    let mut content = super::ics_write::write(calendar);
    // The writer's fixed-offset zone, when the client dropped it.
    if !content.contains("BEGIN:VTIMEZONE")
        && let (Some(start), Some(end)) = (
            rendered.find("BEGIN:VTIMEZONE"),
            rendered.find("END:VTIMEZONE\r\n"),
        )
    {
        const FOOTER: &str = "END:VCALENDAR\r\n";
        let zone = &rendered[start..end + "END:VTIMEZONE\r\n".len()];
        let body = content.strip_suffix(FOOTER).ok_or("no calendar footer")?;
        content = format!("{body}{zone}{FOOTER}");
    }
    Ok(content)
}
