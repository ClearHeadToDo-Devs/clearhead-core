//! Adapt native Habit masters to the existing per-field calendar merge.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;
use std::path::{Path, PathBuf};

use icalendar::{Calendar, Component, Event, Property};
use uuid::Uuid;

use crate::domain::habit_slots::occurrence_id;
use crate::domain::{Action, Habit};
use crate::workspace::MarkdownCharter;

use super::habit_occurrences::{overlay, pending_overrides, slot_key};
use crate::reference::ReferenceEntity;
use crate::workspace::WorkspaceError;
use crate::workspace::actions::{
    parse_tree,
    parser::{escape_description, escape_name},
};
use crate::workspace::resource::{Effect, ResourceLocation};

pub use super::habit_fields::{SeriesBlock, SeriesExceptions};
use super::habit_fields::{description, equivalent_descriptions, facts};
use super::habit_time::{fixed_timezone, fixed_tzid};
use super::reconcile::{
    OutcomeKind, PlanResourceState, Reconcile, kind, reconcile, reconcile_by, stamp_agreed,
};
use super::sync_store::PlansSyncStore;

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
            ),
            exceptions: SeriesExceptions::default(),
        })
    }

    fn local(habit: &Habit, metadata: Option<&serde_json::Value>) -> Result<Self, String> {
        let facts = facts(metadata, habit.definition.id)?;
        Ok(Self {
            title: habit.definition.name.clone(),
            rule: habit.recurrence_rule.clone(),
            description: description(habit),
            block: SeriesBlock::local(habit, facts),
            exceptions: SeriesExceptions::local(facts)?,
        })
    }
}

struct ObservedSeries {
    id: Uuid,
    habit_id: Uuid,
    recurrence_id: Option<Property>,
    uid: String,
    path: PathBuf,
    calendar: PlanResourceState,
    local: SeriesFields,
    peer: SeriesFields<Option<SeriesBlock>>,
}

#[derive(Default)]
pub struct HabitSeriesInput {
    initial: BTreeMap<Uuid, SeriesFields>,
    observed: Vec<ObservedSeries>,
    pending: BTreeMap<Uuid, BTreeMap<String, String>>,
    pub(super) warnings: Vec<String>,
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
        self.initial
            .insert(habit.definition.id, SeriesFields::local(habit, metadata)?);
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
        let mut staged = Self::default();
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
            // Kind changes have a separate review path, never an empty R:.
            return Ok(());
        };
        let title = event.get_summary().ok_or("missing calendar SUMMARY")?;
        if title.trim().is_empty() || title.trim() != title || title.contains(['\r', '\n']) {
            return Err("calendar SUMMARY is not a single native Habit name".into());
        }
        habit.validate()?;
        let mut proposed = habit.clone();
        let block = match SeriesBlock::peer(calendar, event) {
            Ok(block) => Some(block),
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
            recurrence_id: None,
            uid: event.get_uid().ok_or("missing calendar UID")?.to_owned(),
            path: path.to_path_buf(),
            calendar: resource.clone(),
            local: SeriesFields::local(habit, metadata)?,
            peer: SeriesFields {
                title: title.to_owned(),
                rule: proposed.recurrence_rule,
                description: event.get_description().map(str::to_owned),
                block,
                exceptions: SeriesExceptions::peer(event)?,
            },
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
        let previous_pending = pending_overrides(metadata, id)?;
        let mut pending = previous_pending.clone();
        let mut overrides = BTreeMap::new();
        let mut held = BTreeSet::new();
        let source_events = event_spans(&resource.source);
        for (index, event) in calendar
            .components
            .iter()
            .filter_map(|c| c.as_event())
            .enumerate()
        {
            if event.property_value("RECURRENCE-ID").is_none() {
                continue;
            }
            let slot = match slot_key(calendar, event) {
                Ok(slot) => slot,
                Err(error) => {
                    self.warnings.push(format!(
                        "Habit #{id} occurrence override held at {}: {error}",
                        resource.location
                    ));
                    continue;
                }
            };
            let target = occurrence_id(id, &slot);
            let mut validated = habit.definition.clone();
            if let Err(error) = overlay(calendar, event, &mut validated) {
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
            // Retain the source spelling, including zone definitions. The
            // calendar writer injects random UIDs/timestamps into those blocks.
            let retained = apply_patches(
                &resource.source,
                source_events
                    .iter()
                    .enumerate()
                    .filter(|(other, _)| *other != index)
                    .map(|(_, (span, _))| (span.clone(), String::new()))
                    .collect(),
            );
            pending.insert(slot.as_str().to_owned(), retained);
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
                overlay(calendar, event, &mut peer_action)?;
            }
            let peer = SeriesFields::occurrence(&peer_action)?;
            self.observed.push(ObservedSeries {
                id: action.id,
                habit_id: id,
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
            });
        }
        if pending != previous_pending {
            self.pending.insert(id, pending);
        }
        Ok(())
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
            .map(|series| HabitSeriesEntry {
                habit_id: series.habit_id,
                action_id: (series.id != series.habit_id).then_some(series.id),
                name: series.local.title.clone(),
                title: reconcile(
                    &series.local.title,
                    titles.get(&series.id),
                    Some(&series.peer.title),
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
                    Some(&series.peer.description),
                    equivalent_descriptions,
                ),
                // An unreadable field is held, not treated as a missing
                // resource (which would publish the local value).
                block: series.peer.block.as_ref().map_or(Reconcile::NoOp, |block| {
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
            .collect()
    }

    pub(super) fn apply_sidecars(
        &self,
        entries: &[HabitSeriesEntry],
        workspace: &crate::workspace::Workspace,
        resources: &mut [super::reconcile::SyncActionResourceState],
    ) -> Result<BTreeSet<PathBuf>, WorkspaceError> {
        let mut dirty = BTreeSet::new();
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
                updates.push(("frame", block.frame.clone().into()));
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
            let value = serde_json::json!(pending);
            if facts.get("pending_overrides") != Some(&value) {
                facts.insert("pending_overrides".into(), value);
                dirty.insert(path);
            }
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
        let mut pulls: BTreeMap<_, Vec<_>> = BTreeMap::new();
        let mut calendars = BTreeMap::new();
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
                *source = patch_master(source, &series.uid, series.recurrence_id.as_ref(), entry)?;
            }
        }
        effects.extend(calendars.into_iter().map(|(path, source)| Effect::Write {
            path,
            bytes: source.into_bytes(),
        }));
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

/// Replace only the master property lines (including folds). The calendar
/// codec would otherwise reserialize nested zones and alarms with added fields.
fn patch_master(
    source: &str,
    uid: &str,
    recurrence_id: Option<&Property>,
    entry: &HabitSeriesEntry,
) -> Result<String, WorkspaceError> {
    let properties = master_properties(source, uid, recurrence_id);
    let mut patches = Vec::new();
    for (key, outcome) in [("SUMMARY", &entry.title), ("RRULE", &entry.recurrence)] {
        let Reconcile::TakeAction(value) = outcome else {
            continue;
        };
        let span = properties
            .get(key)
            .and_then(|spans| spans.first())
            .ok_or_else(|| {
                WorkspaceError::Parse(format!(
                    "Habit {} master has no {key} to patch",
                    entry.habit_id
                ))
            })?;
        let original = &source[span.clone()];
        let property = read_property(original).map_err(WorkspaceError::Parse)?;
        let mut replacement = Property::new(key, value);
        for parameter in property.params().values() {
            replacement.append_parameter(parameter.clone());
        }
        let line: String = replacement
            .try_into()
            .map_err(|error: std::fmt::Error| WorkspaceError::Parse(error.to_string()))?;
        let line = if original.ends_with("\r\n") {
            line
        } else {
            line.replace("\r\n", "\n")
        };
        patches.push((span.clone(), line));
    }
    let insertion = properties
        .get("UID")
        .and_then(|spans| spans.first())
        .ok_or_else(|| WorkspaceError::Parse("Habit master has no UID".into()))?
        .start;
    let newline = if source.contains("\r\n") {
        "\r\n"
    } else {
        "\n"
    };
    let mut additions = String::new();
    let mut replace = |keys: &[&str], replacements: Vec<Property>| -> Result<(), WorkspaceError> {
        for key in keys {
            if let Some(spans) = properties.get(*key) {
                patches.extend(spans.iter().cloned().map(|span| (span, String::new())));
            }
        }
        for property in replacements {
            let line: String = property
                .try_into()
                .map_err(|e: std::fmt::Error| WorkspaceError::Parse(e.to_string()))?;
            additions.push_str(&line.replace("\r\n", newline));
        }
        Ok(())
    };
    if let Reconcile::TakeAction(body) = &entry.description {
        replace(
            &["DESCRIPTION"],
            body.iter()
                .map(|body| Property::new("DESCRIPTION", body))
                .collect(),
        )?;
    }
    if let Reconcile::TakeAction(block) = &entry.block {
        replace(
            &["DTSTART", "DTEND"],
            block.properties().map_err(WorkspaceError::Parse)?,
        )?;
    }
    if let Reconcile::TakeAction(exceptions) = &entry.exceptions {
        replace(
            &["EXDATE", "RDATE"],
            exceptions.properties().map_err(WorkspaceError::Parse)?,
        )?;
    }
    if !additions.is_empty() {
        patches.push((insertion..insertion, additions));
    }
    if let Reconcile::TakeAction(block) = &entry.block
        && let Some(offset) = block.planned.start.offset
        && block.frame == fixed_tzid(offset)
        && !source
            .lines()
            .any(|line| line == format!("TZID:{}", block.frame))
    {
        let end = source
            .rfind("END:VCALENDAR")
            .ok_or_else(|| WorkspaceError::Parse("missing calendar footer".into()))?;
        patches.push((end..end, fixed_timezone(offset).replace("\r\n", newline)));
    }
    Ok(apply_patches(source, patches))
}

fn read_property(source: &str) -> Result<Property, String> {
    icalendar::parser::unfold(source).parse()
}

fn master_properties(
    source: &str,
    uid: &str,
    recurrence_id: Option<&Property>,
) -> BTreeMap<String, Vec<Range<usize>>> {
    event_spans(source)
        .into_iter()
        .find_map(|(_, properties)| {
            let property = |key: &str| {
                properties
                    .get(key)
                    .and_then(|spans| spans.first())
                    .and_then(|span| read_property(&source[span.clone()]).ok())
            };
            (property("RECURRENCE-ID").as_ref() == recurrence_id
                && property("UID").is_some_and(|property| property.value() == uid))
            .then_some(properties)
        })
        .unwrap_or_default()
}

type EventSpans = (Range<usize>, BTreeMap<String, Vec<Range<usize>>>);

/// Locate source spans in an already parsed calendar, including folded lines
/// and nested alarms. Both patching and retention keep all other bytes intact;
/// this does not decode or serialize calendar values.
fn event_spans(source: &str) -> Vec<EventSpans> {
    let mut events = Vec::new();
    let mut event_start = 0;
    let mut offset = 0;
    let mut lines = source.split_inclusive('\n').peekable();
    let mut event_depth = 0usize;
    let mut properties = BTreeMap::new();
    while let Some(line) = lines.next() {
        let start = offset;
        offset += line.len();
        while lines
            .peek()
            .is_some_and(|line| line.starts_with([' ', '\t']))
        {
            offset += lines.next().unwrap().len();
        }
        let first = line.trim_end_matches(['\r', '\n']);
        if event_depth == 0 {
            if first.eq_ignore_ascii_case("BEGIN:VEVENT") {
                event_start = start;
                event_depth = 1;
            }
            continue;
        }
        let key = first
            .split([';', ':'])
            .next()
            .unwrap_or_default()
            .to_ascii_uppercase();
        match key.as_str() {
            "BEGIN" => event_depth += 1,
            "END" => {
                event_depth -= 1;
                if event_depth == 0 {
                    events.push((event_start..offset, std::mem::take(&mut properties)));
                }
            }
            _ if event_depth == 1 => {
                properties
                    .entry(key)
                    .or_insert_with(Vec::new)
                    .push(start..offset);
            }
            _ => {}
        }
    }
    events
}

fn apply_patches(source: &str, mut patches: Vec<(Range<usize>, String)>) -> String {
    patches.sort_unstable_by_key(|(span, _)| std::cmp::Reverse(span.start));
    let mut updated = source.to_owned();
    for (span, replacement) in patches {
        updated.replace_range(span, &replacement);
    }
    updated
}
