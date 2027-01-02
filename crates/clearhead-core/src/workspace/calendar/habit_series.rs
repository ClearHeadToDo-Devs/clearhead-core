//! Adapt native Habit masters to the existing per-field calendar merge.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::Range;
use std::path::{Path, PathBuf};

use icalendar::{Calendar, CalendarComponent, Component, Event, Property};
use uuid::Uuid;

use crate::domain::habit_recurrence::HabitSchedule;
use crate::domain::habit_slots::{SlotKey, occurrence_id};
use crate::domain::{Action, Habit};
use crate::workspace::MarkdownCharter;

use super::habit_occurrences::{host_zoned, overlay, pending_overrides, recurrence_id, slot_key};
use crate::reference::ReferenceEntity;
use crate::workspace::WorkspaceError;
use crate::workspace::actions::{
    parse_tree,
    parser::{escape_description, escape_name},
};
use crate::workspace::resource::{Effect, ResourceLocation};

use super::habit_adoption::{HabitAdoption, PlanResourceState, append_lines};
pub use super::habit_fields::{SeriesBlock, SeriesExceptions};
use super::habit_fields::{description, equivalent_descriptions, facts};
use super::habit_time::{define_iana_zone, fixed_timezone, fixed_tzid, iana_frame, rezone};
use super::ics_write::write;
use super::kind_change::HabitEnding;
use super::reconcile::{OutcomeKind, Reconcile, kind, reconcile, reconcile_by, stamp_agreed};
use super::sync_store::{DESCRIPTION_FIELD, PlansSyncStore, TITLE_FIELD, UID_FIELD};
use crate::domain::time::Precision;

const TITLE: &str = "habit_title";
const RULE: &str = "habit_rrule";
const DESCRIPTION: &str = "habit_description";
const BLOCK: &str = "habit_block";
const EXCEPTIONS: &str = "habit_exceptions";

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HabitSeriesEntry {
    pub habit_id: Uuid,
    /// A single-occurrence edit targets this Action, not the Habit definition.
    pub action_id: Option<Uuid>,
    pub name: String,
    pub title: Reconcile<String>,
    pub recurrence: Reconcile<String>,
    pub description: Reconcile<Option<String>>,
    pub block: Reconcile<SeriesBlock>,
    pub exceptions: Reconcile<SeriesExceptions>,
}

impl HabitSeriesEntry {
    pub fn target_id(&self) -> Uuid {
        self.action_id.unwrap_or(self.habit_id)
    }

    pub(super) fn outcomes(&self) -> [OutcomeKind; 5] {
        [
            kind(&self.title),
            kind(&self.recurrence),
            kind(&self.description),
            kind(&self.block),
            kind(&self.exceptions),
        ]
    }

    fn pulls_text(&self) -> bool {
        [
            kind(&self.title),
            kind(&self.recurrence),
            kind(&self.description),
            kind(&self.block),
        ]
        .contains(&OutcomeKind::TakeCalendar)
    }
}

impl ReferenceEntity for HabitSeriesEntry {
    fn reference_id(&self) -> Uuid {
        self.target_id()
    }
    fn reference_alias(&self) -> Option<&str> {
        None
    }
}

struct SeriesFields<Block = SeriesBlock> {
    title: String,
    rule: String,
    description: Option<String>,
    block: Block,
    exceptions: SeriesExceptions,
}

/// Record the projection at native materialization, before a first peer edit
/// can arrive. Catch-up and calendar export share these merge-base fields.
pub fn stamp_occurrence_base(
    store: &mut PlansSyncStore,
    action: &Action,
) -> Result<(), WorkspaceError> {
    SeriesFields::occurrence(action)
        .map_err(WorkspaceError::Actions)?
        .stamp(store, action.id)
}

impl SeriesFields {
    fn stamp(&self, store: &mut PlansSyncStore, id: Uuid) -> Result<(), WorkspaceError> {
        store.stamp(id, TITLE, &self.title)?;
        store.stamp(id, RULE, &self.rule)?;
        store.stamp(id, DESCRIPTION, &self.description)?;
        store.stamp(id, BLOCK, &self.block)?;
        store.stamp(id, EXCEPTIONS, &self.exceptions)
    }

    fn occurrence(action: &Action) -> Result<Self, String> {
        Ok(Self {
            title: action.name.clone(),
            rule: String::new(),
            description: action.description.clone(),
            block: SeriesBlock::from_planned(
                action.planned.ok_or("occurrence has no block")?,
                None,
                None,
            ),
            exceptions: SeriesExceptions::default(),
        })
    }

    fn local(
        habit: &Habit,
        metadata: Option<&serde_json::Value>,
        host: Option<&str>,
    ) -> Result<Self, String> {
        let facts = facts(metadata, habit.definition.id)?;
        Ok(Self {
            title: habit.definition.name.clone(),
            rule: habit.recurrence_rule.clone(),
            description: description(habit),
            block: SeriesBlock::local(habit, facts, host),
            exceptions: SeriesExceptions::local(facts)?,
        })
    }
}

struct ObservedSeries {
    id: Uuid,
    habit_id: Uuid,
    /// An occurrence's original slot key; None for the series master.
    slot: Option<String>,
    recurrence_id: Option<Property>,
    uid: String,
    path: PathBuf,
    calendar: PlanResourceState,
    local: SeriesFields,
    peer: SeriesFields<Option<SeriesBlock>>,
    /// The host's previous zone and its zone now, when sync last wrote this
    /// series in the previous one.
    zone_change: Option<(String, String)>,
}

/// A Habit whose series was deleted on the calendar: the user meant it, so
/// sync completes the Habit (`[x]` with `closed` as its `%` date). Its
/// occurrences stay as they are (`process.md`, Habits).
#[derive(Debug, Clone)]
pub struct HabitClosure {
    pub habit_id: Uuid,
    pub name: String,
    /// Relative to the charters directory, as the charter records it.
    pub habits_file: PathBuf,
    pub closed: crate::domain::time::Bound,
}

/// Whether a Habit's series was synced before: a merge base for its rule
/// exists only after both sides agreed on it.
pub fn has_series_bases(store: &PlansSyncStore, id: Uuid) -> bool {
    store
        .actions
        .get(&id)
        .is_some_and(|fields| fields.contains_key(RULE))
}

#[derive(Default)]
pub struct HabitSeriesInput {
    initial: BTreeMap<Uuid, SeriesFields>,
    observed: Vec<ObservedSeries>,
    pending: BTreeMap<Uuid, BTreeMap<String, String>>,
    adopted: Vec<HabitAdoption>,
    ended: Vec<HabitEnding>,
    closed: Vec<HabitClosure>,
    pub(super) warnings: Vec<String>,
    /// The sync host's IANA zone, when it has a name (platform Decision 77).
    pub(super) host_zone: Option<String>,
    /// While observing one series: the host's previous zone, which sync last
    /// wrote it in, and the host's zone now.
    zone_change: Option<(String, String)>,
    /// The IANA zone sync last wrote each series without a zone in.
    pub(super) written: HashMap<Uuid, String>,
    /// Immutable text reads obtained by the host for the resolved pulls.
    pub texts: BTreeMap<PathBuf, (ResourceLocation, String)>,
}

impl HabitSeriesInput {
    pub(super) fn create(
        &mut self,
        habit: &Habit,
        charter: &MarkdownCharter,
        metadata: Option<&serde_json::Value>,
    ) -> Result<(), String> {
        self.initial.insert(
            habit.definition.id,
            SeriesFields::local(habit, metadata, self.host_zone.as_deref())?,
        );
        for sourced in &charter.actions {
            let action = &sourced.action;
            if action
                .native_occurrence
                .as_ref()
                .is_some_and(|o| o.habit_id == habit.definition.id)
            {
                self.initial
                    .insert(action.id, SeriesFields::occurrence(action)?);
            }
        }
        Ok(())
    }

    pub(super) fn observe(
        &mut self,
        habit: &Habit,
        charter: &MarkdownCharter,
        resource: &PlanResourceState,
        calendar: &Calendar,
        event: &Event,
        metadata: Option<&serde_json::Value>,
    ) -> Result<(), String> {
        let written = self.written.get(&habit.definition.id).map(String::as_str);
        // A series sync wrote in the host's previous zone keeps its wall time:
        // it is read, and written again, in the host's zone (Decision 77).
        let zone_change = match (written, self.host_zone.as_deref()) {
            (Some(from), Some(to))
                if from != to
                    && event
                        .properties()
                        .get("DTSTART")
                        .and_then(|start| start.params().get("TZID"))
                        .is_some_and(|tzid| tzid.value() == from) =>
            {
                Some((from.to_owned(), to.to_owned()))
            }
            _ => None,
        };
        let rezoned = zone_change
            .as_ref()
            .map(|(from, to)| {
                let mut calendar = calendar.clone();
                rezone(&mut calendar, from, to).map(|()| calendar)
            })
            .transpose()?;
        let calendar = rezoned.as_ref().unwrap_or(calendar);
        let event = match &rezoned {
            Some(calendar) => calendar
                .events()
                .find(|e| {
                    e.get_uid() == event.get_uid() && e.property_value("RECURRENCE-ID").is_none()
                })
                .ok_or("the series has no master event")?,
            None => event,
        };
        let mut staged = Self {
            host_zone: self.host_zone.clone(),
            zone_change,
            ..Self::default()
        };
        staged.observe_master(
            habit,
            charter
                .habits_file
                .as_deref()
                .ok_or("Habit has no source file")?,
            resource,
            calendar,
            event,
            metadata,
        )?;
        staged.observe_occurrences(habit, charter, resource, calendar, metadata)?;
        self.observed.extend(staged.observed);
        self.pending.extend(staged.pending);
        self.warnings.extend(staged.warnings);
        Ok(())
    }

    fn observe_master(
        &mut self,
        habit: &Habit,
        path: &Path,
        resource: &PlanResourceState,
        calendar: &Calendar,
        event: &Event,
        metadata: Option<&serde_json::Value>,
    ) -> Result<(), String> {
        let Some(rule) = event.property_value("RRULE") else {
            // A kind change is proposed by adoption, never an empty R:.
            return Ok(());
        };
        let title = event.get_summary().ok_or("missing calendar SUMMARY")?;
        if title.trim().is_empty() || title.trim() != title || title.contains(['\r', '\n']) {
            return Err("calendar SUMMARY is not a single native Habit name".into());
        }
        habit.validate()?;
        let mut proposed = habit.clone();
        let local = SeriesFields::local(habit, metadata, self.host_zone.as_deref())?;
        let block = match SeriesBlock::peer(calendar, event, self.host_zone.as_deref()) {
            Ok(block) => Some(block.in_zone_of(&local.block, self.host_zone.as_deref())),
            Err(error) => {
                self.warnings.push(format!(
                    "Habit #{} block held at {}: {error}",
                    habit.definition.id, resource.location
                ));
                None
            }
        };
        if let Some(block) = &block {
            proposed.definition.planned = Some(block.planned);
        }
        proposed.recurrence_rule = rule.trim().to_owned();
        proposed.validate()?;
        self.observed.push(ObservedSeries {
            id: habit.definition.id,
            habit_id: habit.definition.id,
            slot: None,
            recurrence_id: None,
            uid: event.get_uid().ok_or("missing calendar UID")?.to_owned(),
            path: path.to_path_buf(),
            calendar: resource.clone(),
            local,
            peer: SeriesFields {
                title: title.to_owned(),
                rule: proposed.recurrence_rule,
                description: event.get_description().map(str::to_owned),
                block,
                exceptions: SeriesExceptions::peer(event)?,
            },
            zone_change: self.zone_change.clone(),
        });
        Ok(())
    }

    fn observe_occurrences(
        &mut self,
        habit: &Habit,
        charter: &MarkdownCharter,
        resource: &PlanResourceState,
        calendar: &Calendar,
        metadata: Option<&serde_json::Value>,
    ) -> Result<(), String> {
        let id = habit.definition.id;
        let stored = pending_overrides(metadata, id)?;
        let previous_pending = match &self.zone_change {
            Some((from, to)) => stored
                .iter()
                .map(|(key, source)| {
                    let mut calendar: Calendar = source.parse()?;
                    rezone(&mut calendar, from, to)?;
                    Ok((key.clone(), write(calendar)))
                })
                .collect::<Result<BTreeMap<_, _>, String>>()?,
            None => stored.clone(),
        };
        // A move can only land on an occurrence of the series: one whose
        // RECURRENCE-ID names none is held and reported (ics_schedule_spec.md).
        // An unreadable schedule is reported where it is read; it holds
        // nothing here.
        let schedule = calendar_schedule(calendar, self.host_zone.as_deref());
        let names_slot = |key: &SlotKey| {
            schedule
                .as_ref()
                .is_none_or(|schedule| schedule.contains(key).unwrap_or(true))
        };
        let mut pending = previous_pending.clone();
        pending.retain(|key, _| {
            // A key ClearHead cannot read is kept, as other unknown facts are.
            let kept = key.parse::<SlotKey>().map_or(true, |key| names_slot(&key));
            if !kept {
                self.warnings.push(format!(
                    "Habit #{id} waiting occurrence override {key} dropped: it names no occurrence of the series"
                ));
            }
            kept
        });
        let mut overrides = BTreeMap::new();
        let mut held = BTreeSet::new();
        let host_zoned = host_zoned(habit);
        for (index, event) in calendar
            .components
            .iter()
            .filter_map(|c| c.as_event())
            .enumerate()
        {
            if event.property_value("RECURRENCE-ID").is_none() {
                continue;
            }
            let slot = match slot_key(calendar, event, host_zoned) {
                Ok(slot) => slot,
                Err(error) => {
                    self.warnings.push(format!(
                        "Habit #{id} occurrence override held at {}: {error}",
                        resource.location
                    ));
                    continue;
                }
            };
            if !names_slot(&slot) {
                self.warnings.push(format!(
                    "Habit #{id} occurrence override {} held at {}: its RECURRENCE-ID names no occurrence of the series",
                    slot.as_str(),
                    resource.location
                ));
                continue;
            }
            let target = occurrence_id(id, &slot);
            let mut validated = habit.definition.clone();
            if let Err(error) = overlay(calendar, event, &mut validated, host_zoned) {
                held.insert(target);
                self.warnings.push(format!(
                    "Habit #{id} occurrence {} override held at {}: {error}",
                    slot.as_str(),
                    resource.location
                ));
                continue;
            }
            if overrides.insert(target, event).is_some() {
                return Err(format!(
                    "duplicate occurrence override for {}",
                    slot.as_str()
                ));
            }
            // Keep zones and calendar properties with this override alone.
            let mut retained = calendar.clone();
            let mut position = 0;
            retained.components.retain(|component| {
                component.as_event().is_none() || {
                    position += 1;
                    position - 1 == index
                }
            });
            let retained = write(retained);
            // An override written by an earlier release keeps its spelling
            // while its meaning is unchanged.
            let unchanged = previous_pending
                .get(slot.as_str())
                .and_then(|old| old.parse::<Calendar>().ok())
                .is_some_and(|old| write(old) == retained);
            if !unchanged {
                pending.insert(slot.as_str().to_owned(), retained);
            }
        }
        for sourced in &charter.actions {
            let action = &sourced.action;
            let Some(lineage) = action
                .native_occurrence
                .as_ref()
                .filter(|o| o.habit_id == id)
            else {
                continue;
            };
            if held.contains(&action.id) {
                continue;
            }
            pending.remove(&lineage.occurrence_key);
            let local = SeriesFields::occurrence(action)?;
            let event = overrides.get(&action.id).copied();
            let mut peer_action = action.clone();
            if let Some(event) = event {
                overlay(calendar, event, &mut peer_action, host_zoned)?;
            }
            let peer = SeriesFields::occurrence(&peer_action)?;
            self.observed.push(ObservedSeries {
                id: action.id,
                habit_id: id,
                slot: Some(lineage.occurrence_key.clone()),
                recurrence_id: event
                    .and_then(|e| e.properties().get("RECURRENCE-ID"))
                    .cloned(),
                uid: calendar
                    .components
                    .iter()
                    .find_map(|c| c.as_event())
                    .and_then(|e| e.get_uid())
                    .ok_or("missing UID")?
                    .to_owned(),
                path: charter
                    .actions_file
                    .clone()
                    .ok_or("occurrence has no actions file")?,
                calendar: resource.clone(),
                local,
                peer: SeriesFields {
                    title: peer.title,
                    rule: peer.rule,
                    description: peer.description,
                    block: Some(peer.block),
                    exceptions: peer.exceptions,
                },
                zone_change: self.zone_change.clone(),
            });
        }
        if pending != stored {
            self.pending.insert(id, pending);
        }
        Ok(())
    }

    /// Recurring events taken in as Habits this run, written with the merge.
    pub fn adopt(&mut self, adoptions: Vec<HabitAdoption>) {
        self.adopted.extend(adoptions);
    }

    pub fn pending_ids(&self) -> Vec<Uuid> {
        self.pending.keys().copied().collect()
    }

    pub fn plan(&self, store: &PlansSyncStore) -> Result<Vec<HabitSeriesEntry>, WorkspaceError> {
        let titles = store.field_bases(TITLE)?;
        let rules = store.field_bases(RULE)?;
        let descriptions = store.field_bases(DESCRIPTION)?;
        let blocks = store.field_bases(BLOCK)?;
        let exceptions = store.field_bases(EXCEPTIONS)?;
        Ok(self
            .observed
            .iter()
            .map(|series| {
                // The calendar shows an occurrence without an override as it was
                // last agreed: series edits never reach existing occurrences
                // (process.md), and a local edit differs from that base.
                let unedited = series.slot.is_some() && series.recurrence_id.is_none();
                let peer_block = if unedited {
                    blocks.get(&series.id).or(series.peer.block.as_ref())
                } else {
                    series.peer.block.as_ref()
                };
                HabitSeriesEntry {
                    habit_id: series.habit_id,
                    action_id: (series.id != series.habit_id).then_some(series.id),
                    name: series.local.title.clone(),
                    title: reconcile(
                        &series.local.title,
                        titles.get(&series.id),
                        Some(shown(unedited, titles.get(&series.id), &series.peer.title)),
                    ),
                    recurrence: reconcile_by(
                        &series.local.rule,
                        rules.get(&series.id),
                        Some(&series.peer.rule),
                        |left, right| equivalent_rules(left, right),
                    ),
                    description: reconcile_by(
                        &series.local.description,
                        descriptions.get(&series.id),
                        Some(shown(
                            unedited,
                            descriptions.get(&series.id),
                            &series.peer.description,
                        )),
                        equivalent_descriptions,
                    ),
                    // An unreadable field is held, not treated as a missing
                    // resource (which would publish the local value).
                    block: peer_block.map_or(Reconcile::NoOp, |block| {
                        // Decision 77: the calendar's floating time is this
                        // host-zone time, so it is written again with the zone.
                        // A series written in the host's previous zone, read at
                        // its wall time, is written again in the host's zone.
                        if series.local.block.is_host_zoned_form_of(block)
                            || series.zone_change.is_some()
                                && series.slot.is_none()
                                && series.local.block.equivalent(block)
                        {
                            return Reconcile::TakeAction(series.local.block.clone());
                        }
                        reconcile_by(
                            &series.local.block,
                            blocks.get(&series.id),
                            Some(block),
                            SeriesBlock::equivalent,
                        )
                    }),
                    exceptions: reconcile_by(
                        &series.local.exceptions,
                        exceptions.get(&series.id),
                        Some(&series.peer.exceptions),
                        SeriesExceptions::equivalent,
                    ),
                }
            })
            .filter(|entry| entry.outcomes() != [OutcomeKind::NoOp; 5])
            .collect())
    }

    pub fn pull_paths<'a>(&'a self, entries: &[HabitSeriesEntry]) -> BTreeSet<&'a Path> {
        let pulls: BTreeSet<_> = entries
            .iter()
            .filter(|entry| entry.pulls_text())
            .map(|entry| entry.target_id())
            .collect();
        self.observed
            .iter()
            .filter(|series| pulls.contains(&series.id))
            .map(|series| series.path.as_path())
            .chain(self.adopted.iter().map(|a| a.habits_file.as_path()))
            .chain(self.ended.iter().map(|e| e.habits_file.as_path()))
            .chain(self.closed.iter().map(|c| c.habits_file.as_path()))
            .collect()
    }

    pub(super) fn close(&mut self, closure: HabitClosure) {
        self.closed.push(closure);
    }

    /// Habits completed because their series was deleted: id and name.
    pub fn closures(&self) -> Vec<(Uuid, String)> {
        self.closed
            .iter()
            .map(|c| (c.habit_id, c.name.clone()))
            .collect()
    }

    /// Habits an accepted kind change ended (`kind_change::end_habit`): sync
    /// writes their habits text, sidecar link and merge bases. The one-off
    /// starts from the series' last agreed name and description, so a rename
    /// the phone made with the kind change is pulled, not overwritten.
    pub fn end(
        &mut self,
        endings: Vec<HabitEnding>,
        store: &mut PlansSyncStore,
    ) -> Result<(), WorkspaceError> {
        for ending in &endings {
            let series = store
                .actions
                .get(&ending.habit_id)
                .cloned()
                .unwrap_or_default();
            for (from, to) in [(TITLE, TITLE_FIELD), (DESCRIPTION, DESCRIPTION_FIELD)] {
                if let Some(base) = series.get(from) {
                    store.stamp(ending.action_id, to, base)?;
                }
            }
        }
        self.ended.extend(endings);
        Ok(())
    }

    /// The actions files an ending changed.
    pub(super) fn ended_actions_files(&self) -> impl Iterator<Item = &PathBuf> {
        self.ended.iter().map(|ending| &ending.actions_file)
    }

    pub(super) fn apply_sidecars(
        &self,
        entries: &[HabitSeriesEntry],
        workspace: &crate::workspace::Workspace,
        resources: &mut [super::reconcile::SyncActionResourceState],
    ) -> Result<BTreeSet<PathBuf>, WorkspaceError> {
        let mut dirty = BTreeSet::new();
        for ending in &self.ended {
            let resource = resources
                .iter_mut()
                .find(|r| r.actions_file == ending.actions_file)
                .ok_or_else(|| {
                    WorkspaceError::Parse("ended Habit sidecar evidence is missing".into())
                })?;
            let link = resource
                .sidecar
                .actions
                .entry(ending.action_id.to_string())
                .or_default();
            link.occurrence = None;
            link.plan = Some(crate::workspace::sidecar::ActionPlanLink {
                uid: ending.uid.clone(),
                occurrence_key: None,
                extra: Default::default(),
            });
            if ending.closed.is_none()
                && let Some(habits) = resource
                    .sidecar
                    .extra
                    .get_mut("habits")
                    .and_then(serde_json::Value::as_object_mut)
            {
                habits.remove(&ending.habit_id.to_string());
            }
            dirty.insert(ending.actions_file.clone());
        }
        for adoption in &self.adopted {
            let (path, facts) = habit_sidecar(workspace, resources, adoption.id)?;
            facts.extend(adoption.facts.as_object().cloned().unwrap_or_default());
            dirty.insert(path);
        }
        for entry in entries {
            if entry.action_id.is_some() {
                continue;
            }
            if !matches!(entry.block, Reconcile::TakeCalendar(_))
                && !matches!(entry.exceptions, Reconcile::TakeCalendar(_))
            {
                continue;
            }
            let (path, facts) = habit_sidecar(workspace, resources, entry.habit_id)?;
            let mut updates = Vec::new();
            if let Reconcile::TakeCalendar(block) = &entry.block {
                updates.push(("frame", block.habit_frame().into()));
            }
            if let Reconcile::TakeCalendar(exceptions) = &entry.exceptions {
                updates.push(("exdate", serde_json::json!(exceptions.exdate)));
                updates.push(("rdate", serde_json::json!(exceptions.rdate)));
            }
            for (key, value) in updates {
                if facts.get(key) != Some(&value) {
                    facts.insert(key.into(), value);
                    dirty.insert(path.clone());
                }
            }
        }
        for (id, pending) in &self.pending {
            let (path, facts) = habit_sidecar(workspace, resources, *id)?;
            if pending.is_empty() {
                if facts.remove("pending_overrides").is_some() {
                    dirty.insert(path);
                }
                continue;
            }
            let value = serde_json::json!(pending);
            if facts.get("pending_overrides") != Some(&value) {
                facts.insert("pending_overrides".into(), value);
                dirty.insert(path);
            }
        }
        let ended = self.ended.iter().filter(|e| e.closed.is_some());
        let closed = ended
            .map(|e| e.habit_id)
            .chain(self.closed.iter().map(|c| c.habit_id));
        for id in closed {
            dirty.extend(forget_waiting_moves(workspace, resources, id));
        }
        Ok(dirty)
    }

    pub(super) fn prepare(
        self,
        entries: &[HabitSeriesEntry],
        store: &mut PlansSyncStore,
        effects: &mut Vec<Effect>,
    ) -> Result<(), WorkspaceError> {
        for (id, fields) in self.initial {
            fields.stamp(store, id)?;
        }
        // A closed Habit forgets its bases, so reopening it publishes it again.
        let forgotten = self
            .ended
            .iter()
            .flat_map(|ending| [ending.habit_id, ending.action_id])
            .chain(self.closed.iter().map(|closure| closure.habit_id));
        for id in forgotten {
            if let Some(fields) = store.actions.get_mut(&id) {
                for key in [TITLE, RULE, DESCRIPTION, BLOCK, EXCEPTIONS] {
                    fields.remove(key);
                }
            }
        }
        let mut pulls: BTreeMap<_, Vec<_>> = BTreeMap::new();
        let mut calendars = BTreeMap::new();
        // A foreign UID is the evidence the lost-calendar guard looks for.
        for series in self.observed.iter().filter(|s| s.slot.is_none()) {
            if series.uid != series.id.to_string() {
                store.stamp(series.id, UID_FIELD, &series.uid)?;
            }
        }
        let observed: BTreeMap<_, _> = self
            .observed
            .into_iter()
            .map(|series| (series.id, series))
            .collect();
        for entry in entries {
            let id = entry.target_id();
            let series = observed.get(&id).ok_or_else(|| {
                WorkspaceError::Parse(format!("missing calendar evidence for Habit {id}"))
            })?;
            stamp_agreed(store, id, TITLE, &entry.title)?;
            stamp_agreed(store, id, RULE, &entry.recurrence)?;
            stamp_agreed(store, id, DESCRIPTION, &entry.description)?;
            stamp_agreed(store, id, BLOCK, &entry.block)?;
            stamp_agreed(store, id, EXCEPTIONS, &entry.exceptions)?;
            if entry.pulls_text() {
                pulls.entry(&series.path).or_default().push(entry);
            }
            if entry.outcomes().contains(&OutcomeKind::TakeAction) {
                let source = calendars
                    .entry(series.calendar.location.clone())
                    .or_insert_with(|| series.calendar.source.clone());
                *source = edit_event(source, series, entry)?;
            }
        }
        effects.extend(calendars.into_iter().map(|(path, source)| Effect::Write {
            path,
            bytes: source.into_bytes(),
        }));
        let mut adopted: BTreeMap<_, Vec<_>> = BTreeMap::new();
        for adoption in &self.adopted {
            adopted
                .entry(&adoption.habits_file)
                .or_default()
                .push(adoption);
        }
        for (path, adoptions) in adopted {
            let (location, source) = self.texts.get(path).ok_or_else(|| {
                WorkspaceError::Parse(format!("missing text evidence for {}", path.display()))
            })?;
            effects.push(Effect::Write {
                path: location.clone(),
                bytes: append_lines(source, &adoptions).into_bytes(),
            });
        }
        for (path, entries) in pulls {
            let (location, source) = self.texts.get(path).ok_or_else(|| {
                WorkspaceError::Parse(format!("missing text evidence for {}", path.display()))
            })?;
            if let Some(Effect::Write { bytes, .. }) = effects
                .iter_mut()
                .find(|effect| matches!(effect, Effect::Write { path, .. } if path == location))
            {
                let source = std::str::from_utf8(bytes)
                    .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
                *bytes = patch_text(source, &entries)?.into_bytes();
            } else {
                effects.push(Effect::Write {
                    path: location.clone(),
                    bytes: patch_text(source, &entries)?.into_bytes(),
                });
            }
        }
        // After adoption appends and pulls, so each habits file is one write.
        let endings = self
            .ended
            .iter()
            .map(|e| (&e.habits_file, e.habit_id, e.closed))
            .chain(
                self.closed
                    .iter()
                    .map(|c| (&c.habits_file, c.habit_id, Some(c.closed))),
            );
        for (habits_file, habit_id, closed) in endings {
            let (location, source) = self.texts.get(habits_file).ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "missing text evidence for {}",
                    habits_file.display()
                ))
            })?;
            if let Some(Effect::Write { bytes, .. }) = effects
                .iter_mut()
                .find(|effect| matches!(effect, Effect::Write { path, .. } if path == location))
            {
                let source = std::str::from_utf8(bytes)
                    .map_err(|error| WorkspaceError::Parse(error.to_string()))?;
                *bytes = end_text(source, habit_id, closed)?.into_bytes();
            } else {
                effects.push(Effect::Write {
                    path: location.clone(),
                    bytes: end_text(source, habit_id, closed)?.into_bytes(),
                });
            }
        }
        Ok(())
    }
}

fn habit_sidecar<'a>(
    workspace: &crate::workspace::Workspace,
    resources: &'a mut [super::reconcile::SyncActionResourceState],
    id: Uuid,
) -> Result<(PathBuf, &'a mut serde_json::Map<String, serde_json::Value>), WorkspaceError> {
    let charter = workspace
        .charters
        .iter()
        .find(|charter| charter.habits.iter().any(|h| h.definition.id == id))
        .ok_or_else(|| WorkspaceError::Parse("Habit has no owning charter".into()))?;
    let resource = resources
        .iter_mut()
        .find(|r| Some(&r.actions_file) == charter.actions_file.as_ref())
        .ok_or_else(|| WorkspaceError::Parse("Habit sidecar evidence is missing".into()))?;
    let path = resource.actions_file.clone();
    let habits = resource
        .sidecar
        .extra
        .entry("habits".into())
        .or_insert_with(|| serde_json::json!({}));
    let facts = habits
        .as_object_mut()
        .ok_or_else(|| WorkspaceError::Parse("invalid habits sidecar".into()))?
        .entry(id.to_string())
        .or_insert_with(|| serde_json::json!({}));
    let facts = facts
        .as_object_mut()
        .ok_or_else(|| WorkspaceError::Parse("invalid Habit sidecar".into()))?;
    Ok((path, facts))
}

/// A Habit whose series ended keeps no waiting move: no slot is left for it,
/// and a reopened Habit publishes its series afresh. Returns the sidecar's
/// actions file when a move was dropped.
fn forget_waiting_moves(
    workspace: &crate::workspace::Workspace,
    resources: &mut [super::reconcile::SyncActionResourceState],
    id: Uuid,
) -> Option<PathBuf> {
    let charter = workspace
        .charters
        .iter()
        .find(|charter| charter.habits.iter().any(|h| h.definition.id == id))?;
    let resource = resources
        .iter_mut()
        .find(|r| Some(&r.actions_file) == charter.actions_file.as_ref())?;
    let habits = resource.sidecar.extra.get_mut("habits")?;
    let facts = habits.get_mut(id.to_string().as_str())?.as_object_mut()?;
    facts.remove("pending_overrides")?;
    Some(resource.actions_file.clone())
}

/// What the calendar shows: the merge base for an occurrence it has no
/// override for, otherwise the observed peer value.
fn shown<'a, T>(unedited: bool, base: Option<&'a T>, peer: &'a T) -> &'a T {
    if unedited { base.unwrap_or(peer) } else { peer }
}

fn equivalent_rules(left: &str, right: &str) -> bool {
    fn parts(rule: &str) -> Vec<String> {
        let rule = rule.to_ascii_uppercase();
        let mut parts = rule.split(';').map(str::to_owned).collect::<Vec<_>>();
        parts.sort_unstable();
        parts
    }
    left == right || parts(left) == parts(right)
}

/// Patch the owning root's syntax spans, never reformat template steps or
/// reserialize unrelated native fields.
fn patch_text(source: &str, entries: &[&HabitSeriesEntry]) -> Result<String, WorkspaceError> {
    let parse = |text| parse_tree(text).map_err(WorkspaceError::Parse);
    let tree = parse(source)?;
    let root = tree.root_node();
    let mut cursor = root.walk();
    let targets: BTreeMap<_, _> = entries
        .iter()
        .map(|entry| (entry.target_id(), *entry))
        .collect();
    let mut found = BTreeSet::new();
    let mut patches = Vec::new();
    for row in root
        .named_children(&mut cursor)
        .filter(|node| node.kind() == "root_action")
    {
        let mut metadata_cursor = row.walk();
        let metadata = row
            .children_by_field_name("metadata", &mut metadata_cursor)
            .collect::<Vec<_>>();
        let id = metadata
            .iter()
            .find(|node| node.kind() == "id")
            .and_then(|node| source[node.byte_range()].strip_prefix('#'))
            .and_then(|id| Uuid::parse_str(id.trim()).ok());
        let Some(entry) = id.and_then(|id| targets.get(&id)) else {
            continue;
        };
        if !found.insert(entry.target_id()) {
            return Err(WorkspaceError::Parse(format!(
                "duplicate Habit row #{}",
                entry.habit_id
            )));
        }
        if let Reconcile::TakeCalendar(title) = &entry.title {
            let name = row
                .child_by_field_name("name")
                .ok_or_else(|| WorkspaceError::Parse("Habit row has no name".into()))?;
            let span = name.byte_range();
            let end = span.start + source[span.clone()].trim_end().len();
            patches.push((span.start..end, escape_name(title)));
        }
        if let Reconcile::TakeCalendar(body) = &entry.description {
            let replacement = body
                .as_ref()
                .map(|body| format!("${}$", escape_description(body)))
                .unwrap_or_default();
            if let Some(node) = metadata.iter().find(|node| node.kind() == "description") {
                patches.push((node.byte_range(), replacement));
            } else if !replacement.is_empty() {
                let name = row.child_by_field_name("name").unwrap();
                patches.push((name.end_byte()..name.end_byte(), format!(" {replacement} ")));
            }
        }
        if let Reconcile::TakeCalendar(block) = &entry.block {
            let field = metadata
                .iter()
                .find(|node| node.kind() == "do_date")
                .ok_or_else(|| WorkspaceError::Parse("Habit row has no planned block".into()))?;
            let start = field
                .child_by_field_name("start")
                .ok_or_else(|| WorkspaceError::Parse("Habit block has no start".into()))?;
            let end = field
                .child_by_field_name("end")
                .or_else(|| field.child_by_field_name("duration"))
                .map_or(start.end_byte(), |node| node.end_byte());
            patches.push((start.start_byte()..end, block.planned.to_string()));
        }
        if let Reconcile::TakeCalendar(rule) = &entry.recurrence {
            let recurrence = metadata
                .iter()
                .find_map(|node| node.child_by_field_name("recurrence"))
                .ok_or_else(|| WorkspaceError::Parse("Habit row has no R: field".into()))?;
            let span = recurrence.byte_range();
            let original = &source[span.clone()];
            let prefix_len = original.len()
                - original
                    .strip_prefix("R:")
                    .unwrap_or(original)
                    .trim_start()
                    .len();
            patches.push((span.start + prefix_len..span.end, rule.clone()));
        }
    }
    if found.len() != targets.len() {
        return Err(WorkspaceError::Parse(
            "cannot locate all Habit rows for calendar pulls".into(),
        ));
    }
    let updated = apply_patches(source, patches);
    if parse(&updated)?.root_node().has_error() {
        return Err(WorkspaceError::Parse(
            "calendar changes cannot be represented in Habit text".into(),
        ));
    }
    Ok(updated)
}

/// Edit the series master or an occurrence's override through the calendar
/// library, creating the override when the calendar has none yet. Every other
/// component keeps its meaning (Decision 9).
fn edit_event(
    source: &str,
    series: &ObservedSeries,
    entry: &HabitSeriesEntry,
) -> Result<String, WorkspaceError> {
    let mut calendar: Calendar = source.parse().map_err(WorkspaceError::Parse)?;
    if let Some((from, to)) = &series.zone_change {
        rezone(&mut calendar, from, to).map_err(WorkspaceError::Parse)?;
    }
    let mut recurrence = series.recurrence_id.clone();
    if recurrence.is_none()
        && let Some(slot) = &series.slot
    {
        let occurrence = new_override(&calendar, series, slot).map_err(WorkspaceError::Parse)?;
        recurrence = occurrence.properties().get("RECURRENCE-ID").cloned();
        calendar.push(occurrence);
        add_fixed_zone(&mut calendar, &series.local.block)?;
    }
    edit_component(&mut calendar, &series.uid, recurrence.as_ref(), entry)?;
    Ok(write(calendar))
}

/// Apply an entry's local wins to the event at `(uid, recurrence_id)`.
fn edit_component(
    calendar: &mut Calendar,
    uid: &str,
    recurrence_id: Option<&Property>,
    entry: &HabitSeriesEntry,
) -> Result<(), WorkspaceError> {
    let block = match &entry.block {
        Reconcile::TakeAction(block) => Some(written_block(calendar, uid, recurrence_id, block)?),
        _ => None,
    };
    let event = calendar
        .events_mut()
        .find(|event| {
            event.get_uid() == Some(uid) && event.properties().get("RECURRENCE-ID") == recurrence_id
        })
        .ok_or_else(|| {
            WorkspaceError::Parse(format!("Habit {} has no calendar event", entry.habit_id))
        })?;
    for (key, outcome) in [("SUMMARY", &entry.title), ("RRULE", &entry.recurrence)] {
        let Reconcile::TakeAction(value) = outcome else {
            continue;
        };
        let original = event.properties().get(key).ok_or_else(|| {
            WorkspaceError::Parse(format!(
                "Habit {} master has no {key} to patch",
                entry.habit_id
            ))
        })?;
        let mut replacement = Property::new(key, value);
        for parameter in original.params().values() {
            replacement.append_parameter(parameter.clone());
        }
        event.append_property(replacement);
    }
    let mut replace = |keys: &[&str], replacements: Vec<Property>| {
        for key in keys {
            event.remove_property(key);
            event.remove_multi_property(key);
        }
        for property in replacements {
            if matches!(property.key(), "EXDATE" | "RDATE") {
                event.append_multi_property(property);
            } else {
                event.append_property(property);
            }
        }
    };
    if let Reconcile::TakeAction(body) = &entry.description {
        replace(
            &["DESCRIPTION"],
            body.iter()
                .map(|body| Property::new("DESCRIPTION", body))
                .collect(),
        );
    }
    if let Some(block) = &block {
        replace(
            &["DTSTART", "DTEND"],
            block.properties().map_err(WorkspaceError::Parse)?,
        );
    }
    if let Reconcile::TakeAction(exceptions) = &entry.exceptions {
        replace(
            &["EXDATE", "RDATE"],
            exceptions.properties().map_err(WorkspaceError::Parse)?,
        );
    }
    if let Some(block) = &block {
        add_fixed_zone(calendar, block)?;
    }
    Ok(())
}

/// The block as the calendar gets it: an override of a floating time takes
/// the series zone, as a new override does (Decision 77); the master and
/// every other frame keep theirs.
fn written_block(
    calendar: &Calendar,
    uid: &str,
    recurrence_id: Option<&Property>,
    block: &SeriesBlock,
) -> Result<SeriesBlock, WorkspaceError> {
    let master = calendar.events().find(|event| {
        event.get_uid() == Some(uid) && event.property_value("RECURRENCE-ID").is_none()
    });
    match master {
        Some(master) if recurrence_id.is_some() && block.frame == "floating" => {
            override_block(calendar, master, block).map_err(WorkspaceError::Parse)
        }
        _ => Ok(block.clone()),
    }
}

/// An override for an occurrence the calendar so far shows only through its
/// master: the master's other properties (alarms, extensions) with the
/// occurrence's own name, description and block, at its original slot.
fn new_override(calendar: &Calendar, series: &ObservedSeries, slot: &str) -> Result<Event, String> {
    let master = calendar
        .events()
        .find(|event| {
            event.get_uid() == Some(series.uid.as_str())
                && event.property_value("RECURRENCE-ID").is_none()
        })
        .ok_or("the series has no master event")?;
    let mut occurrence = master.clone();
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
        occurrence.remove_property(key);
        occurrence.remove_multi_property(key);
    }
    occurrence.append_property(recurrence_id(calendar, master, slot)?);
    occurrence.summary(&series.local.title);
    if let Some(body) = &series.local.description {
        occurrence.description(body);
    }
    for property in override_block(calendar, master, &series.local.block)?.properties()? {
        occurrence.append_property(property);
    }
    Ok(occurrence)
}

/// The occurrence's block in the series' IANA zone when the series has one,
/// so the phone shows the same zone; otherwise its written frame.
fn override_block(
    calendar: &Calendar,
    master: &Event,
    block: &SeriesBlock,
) -> Result<SeriesBlock, String> {
    let zoned = SeriesBlock::peer(calendar, master, None)
        .ok()
        .filter(|series| series.frame.parse::<chrono_tz::Tz>().is_ok())
        .map(|series| SeriesBlock {
            planned: block.planned,
            frame: series.frame,
            end_frame: None,
        })
        .filter(|zoned| zoned.properties().is_ok());
    Ok(zoned.unwrap_or_else(|| block.clone()))
}

/// The IANA zone sync last wrote each series without a zone in, from the
/// merge base (Decision 77).
pub(super) fn written_zones(
    store: &PlansSyncStore,
) -> Result<HashMap<Uuid, String>, WorkspaceError> {
    let blocks: HashMap<Uuid, SeriesBlock> = store.field_bases(BLOCK)?;
    Ok(blocks
        .into_iter()
        .filter(|(_, block)| {
            block.planned.start.zone.is_none()
                && block.planned.end.is_none_or(|end| end.zone.is_none())
                && block.planned.start.offset.is_none()
                && block.planned.start.precision != Precision::Day
                && iana_frame(&block.frame)
        })
        .map(|(id, block)| (id, block.frame))
        .collect())
}

/// The recurrence set of the calendar's series master, which a RECURRENCE-ID
/// names an instance of (RFC 5545 3.8.4.4), read as a Habit would read it.
fn calendar_schedule(calendar: &Calendar, host: Option<&str>) -> Option<HabitSchedule> {
    let master = calendar
        .components
        .iter()
        .filter_map(CalendarComponent::as_event)
        .find(|event| event.property_value("RECURRENCE-ID").is_none())?;
    let block = SeriesBlock::peer(calendar, master, host).ok()?;
    let exceptions = SeriesExceptions::peer(master).ok()?;
    HabitSchedule::new(
        block.planned.start,
        master.property_value("RRULE")?.trim(),
        Some(block.habit_frame()),
        &exceptions.exdate,
        &exceptions.rdate,
    )
    .ok()
}

/// Define the zone a block is written in the first time it reaches this
/// calendar: a ClearHead fixed-offset zone, or an IANA zone (Decision 77).
fn add_fixed_zone(calendar: &mut Calendar, block: &SeriesBlock) -> Result<(), WorkspaceError> {
    // The end may be in a zone of its own (Decision 81).
    if let (Some(end_frame), Some(end)) = (&block.end_frame, block.planned.end)
        && super::habit_time::iana_frame(end_frame)
    {
        define_iana_zone(calendar, end_frame, end.local).map_err(WorkspaceError::Parse)?;
    }
    let defined = calendar.components.iter().any(|component| {
        matches!(component, CalendarComponent::Other(zone)
            if zone.component_kind() == "VTIMEZONE"
                && zone.property_value("TZID") == Some(block.frame.as_str()))
    });
    if super::habit_time::iana_frame(&block.frame) {
        return define_iana_zone(calendar, &block.frame, block.planned.start.local)
            .map_err(WorkspaceError::Parse);
    }
    let Some(offset) = block.planned.start.offset else {
        return Ok(());
    };
    if block.frame == fixed_tzid(offset) && !defined {
        let zone: CalendarComponent = fixed_timezone(offset)
            .parse()
            .map_err(WorkspaceError::Parse)?;
        calendar.components.push(zone);
    }
    Ok(())
}

/// Complete a Habit's row (`[x]` and its `%` date before its id), or, with
/// no `closed` date, remove the row and its template because it moved to the
/// actions file. Other rows keep their bytes.
fn end_text(
    source: &str,
    habit_id: Uuid,
    closed: Option<crate::domain::time::Bound>,
) -> Result<String, WorkspaceError> {
    let parse = |text| parse_tree(text).map_err(WorkspaceError::Parse);
    let tree = parse(source)?;
    let root = tree.root_node();
    let mut cursor = root.walk();
    let row = root
        .named_children(&mut cursor)
        .filter(|node| node.kind() == "root_action")
        .find_map(|row| {
            let mut metadata_cursor = row.walk();
            let id = row
                .children_by_field_name("metadata", &mut metadata_cursor)
                .find(|node| node.kind() == "id")?;
            let written = source[id.byte_range()].strip_prefix('#')?.trim();
            (Uuid::parse_str(written).ok()? == habit_id).then_some((row, id))
        });
    let Some((row, id)) = row else {
        return Err(WorkspaceError::Parse(format!(
            "cannot locate the Habit row #{habit_id}"
        )));
    };
    let patches = match closed {
        Some(closed) => {
            let state = row
                .child_by_field_name("state")
                .ok_or_else(|| WorkspaceError::Parse("Habit row has no state".into()))?;
            vec![
                (state.byte_range(), "[x]".to_owned()),
                (id.start_byte()..id.start_byte(), format!("%{closed} ")),
            ]
        }
        None => {
            let rest = &source[row.end_byte()..];
            let newline = if rest.starts_with("\r\n") {
                2
            } else {
                usize::from(rest.starts_with('\n'))
            };
            vec![(row.start_byte()..row.end_byte() + newline, String::new())]
        }
    };
    let updated = apply_patches(source, patches);
    if parse(&updated)?.root_node().has_error() {
        return Err(WorkspaceError::Parse(
            "the ended Habit cannot be represented in Habit text".into(),
        ));
    }
    Ok(updated)
}

fn apply_patches(source: &str, mut patches: Vec<(Range<usize>, String)>) -> String {
    patches.sort_unstable_by_key(|(span, _)| std::cmp::Reverse(span.start));
    let mut updated = source.to_owned();
    for (span, replacement) in patches {
        updated.replace_range(span, &replacement);
    }
    updated
}

#[cfg(test)]
mod tests {
    use super::*;

    const UID: &str = "01951111-0000-7000-8000-000000000061";

    fn resource() -> String {
        [
            "BEGIN:VCALENDAR",
            "VERSION:2.0",
            "PRODID:-//ClearHead//edit_event//EN",
            "BEGIN:VEVENT",
            &format!("UID:{UID}"),
            "DTSTAMP:20261101T000000Z",
            "DTSTART:20261105T090000",
            "SUMMARY;LANGUAGE=en:Review",
            "RRULE:FREQ=DAILY;COUNT=4",
            "EXDATE:20261107T090000",
            "EXDATE:20261108T090000",
            "X-PEER;X-SOURCE=phone:keep\\, this",
            "BEGIN:VALARM",
            "TRIGGER:-PT10M",
            "ACTION:DISPLAY",
            "DESCRIPTION:Reminder",
            "END:VALARM",
            "END:VEVENT",
            "BEGIN:VEVENT",
            &format!("UID:{UID}"),
            "DTSTAMP:20261101T000000Z",
            "RECURRENCE-ID:20261106T090000",
            "DTSTART:20261106T110000",
            "SUMMARY:Moved slot",
            "END:VEVENT",
            "END:VCALENDAR",
            "",
        ]
        .join("\r\n")
    }

    fn rename(title: &str) -> HabitSeriesEntry {
        HabitSeriesEntry {
            habit_id: Uuid::parse_str(UID).unwrap(),
            action_id: None,
            name: title.into(),
            title: Reconcile::TakeAction(title.into()),
            recurrence: Reconcile::NoOp,
            description: Reconcile::NoOp,
            block: Reconcile::NoOp,
            exceptions: Reconcile::NoOp,
        }
    }

    #[test]
    fn a_series_edit_keeps_alarms_overrides_exceptions_and_extensions() {
        let mut calendar: Calendar = resource().parse().unwrap();
        edit_component(&mut calendar, UID, None, &rename("Weekly, review")).unwrap();
        let written = write(calendar);
        let calendar: Calendar = written.parse().unwrap();
        let master = calendar
            .events()
            .find(|event| event.property_value("RECURRENCE-ID").is_none())
            .unwrap();
        assert_eq!(master.get_summary(), Some("Weekly, review"));
        let summary = &master.properties()["SUMMARY"];
        assert_eq!(summary.params()["LANGUAGE"].value(), "en");
        assert_eq!(master.multi_properties()["EXDATE"].len(), 2, "{written}");
        assert_eq!(master.property_value("X-PEER"), Some("keep, this"));
        let alarm = &master.components()[0];
        assert_eq!(alarm.property_value("TRIGGER"), Some("-PT10M"));
        assert!(alarm.property_value("DTSTAMP").is_none(), "{written}");
        let moved = calendar
            .events()
            .find(|event| event.property_value("RECURRENCE-ID").is_some())
            .unwrap();
        assert_eq!(moved.get_summary(), Some("Moved slot"));
        assert_eq!(written.matches("DTSTAMP:").count(), 2, "{written}");
    }
}
