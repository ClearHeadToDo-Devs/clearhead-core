//! Adapt native Habit masters to the existing per-field calendar merge.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;
use std::path::{Path, PathBuf};

use icalendar::{Calendar, Component, Event, Property};
use uuid::Uuid;

use crate::domain::Habit;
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
    pub name: String,
    pub title: Reconcile<String>,
    pub recurrence: Reconcile<String>,
    pub description: Reconcile<Option<String>>,
    pub block: Reconcile<SeriesBlock>,
    pub exceptions: Reconcile<SeriesExceptions>,
}

impl HabitSeriesEntry {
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
        self.habit_id
    }
    fn reference_alias(&self) -> Option<&str> {
        None
    }
}

struct SeriesFields {
    title: String,
    rule: String,
    description: Option<String>,
    block: SeriesBlock,
    exceptions: SeriesExceptions,
}

impl SeriesFields {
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
    uid: String,
    path: PathBuf,
    calendar: PlanResourceState,
    local: SeriesFields,
    peer: SeriesFields,
}

#[derive(Default)]
pub struct HabitSeriesInput {
    initial: BTreeMap<Uuid, SeriesFields>,
    observed: Vec<ObservedSeries>,
    /// Immutable text reads obtained by the host for the resolved pulls.
    pub texts: BTreeMap<PathBuf, (ResourceLocation, String)>,
}

impl HabitSeriesInput {
    pub(super) fn create(
        &mut self,
        habit: &Habit,
        metadata: Option<&serde_json::Value>,
    ) -> Result<(), String> {
        self.initial
            .insert(habit.definition.id, SeriesFields::local(habit, metadata)?);
        Ok(())
    }

    pub(super) fn observe(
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
        if event.property_value("DTSTART").is_none() {
            return Err("missing calendar DTSTART".into());
        }
        habit.validate()?;
        let mut proposed = habit.clone();
        let block = SeriesBlock::peer(calendar, event)?;
        proposed.definition.planned = Some(block.planned);
        proposed.recurrence_rule = rule.trim().to_owned();
        proposed.validate()?;
        self.observed.push(ObservedSeries {
            id: habit.definition.id,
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
                habit_id: series.id,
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
                block: reconcile_by(
                    &series.local.block,
                    blocks.get(&series.id),
                    Some(&series.peer.block),
                    SeriesBlock::equivalent,
                ),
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
            .map(|entry| entry.habit_id)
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
            if !matches!(entry.block, Reconcile::TakeCalendar(_))
                && !matches!(entry.exceptions, Reconcile::TakeCalendar(_))
            {
                continue;
            }
            let charter = workspace
                .charters
                .iter()
                .find(|charter| {
                    charter
                        .habits
                        .iter()
                        .any(|habit| habit.definition.id == entry.habit_id)
                })
                .ok_or_else(|| WorkspaceError::Parse("Habit has no owning charter".into()))?;
            let resource = resources
                .iter_mut()
                .find(|resource| Some(&resource.actions_file) == charter.actions_file.as_ref())
                .ok_or_else(|| WorkspaceError::Parse("Habit sidecar evidence is missing".into()))?;
            let habits = resource
                .sidecar
                .extra
                .entry("habits".into())
                .or_insert_with(|| serde_json::json!({}));
            let habits = habits
                .as_object_mut()
                .ok_or_else(|| WorkspaceError::Parse("invalid habits sidecar".into()))?;
            let facts = habits
                .entry(entry.habit_id.to_string())
                .or_insert_with(|| serde_json::json!({}));
            let facts = facts
                .as_object_mut()
                .ok_or_else(|| WorkspaceError::Parse("invalid Habit sidecar".into()))?;
            if let Reconcile::TakeCalendar(block) = &entry.block {
                facts.insert("frame".into(), block.frame.clone().into());
            }
            if let Reconcile::TakeCalendar(exceptions) = &entry.exceptions {
                facts.insert("exdate".into(), serde_json::json!(exceptions.exdate));
                facts.insert("rdate".into(), serde_json::json!(exceptions.rdate));
            }
            dirty.insert(resource.actions_file.clone());
        }
        Ok(dirty)
    }

    pub(super) fn prepare(
        self,
        entries: &[HabitSeriesEntry],
        store: &mut PlansSyncStore,
    ) -> Result<Vec<Effect>, WorkspaceError> {
        for (id, fields) in self.initial {
            store.stamp(id, TITLE, &fields.title)?;
            store.stamp(id, RULE, &fields.rule)?;
            store.stamp(id, DESCRIPTION, &fields.description)?;
            store.stamp(id, BLOCK, &fields.block)?;
            store.stamp(id, EXCEPTIONS, &fields.exceptions)?;
        }
        let mut effects = Vec::new();
        let mut pulls: BTreeMap<_, Vec<_>> = BTreeMap::new();
        let observed: BTreeMap<_, _> = self
            .observed
            .into_iter()
            .map(|series| (series.id, series))
            .collect();
        for entry in entries {
            let id = entry.habit_id;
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
                effects.push(Effect::Write {
                    path: series.calendar.location.clone(),
                    bytes: patch_master(&series.calendar.source, &series.uid, entry)?.into_bytes(),
                });
            }
        }
        for (path, entries) in pulls {
            let (location, source) = self.texts.get(path).ok_or_else(|| {
                WorkspaceError::Parse(format!("missing text evidence for {}", path.display()))
            })?;
            effects.push(Effect::Write {
                path: location.clone(),
                bytes: patch_text(source, &entries)?.into_bytes(),
            });
        }
        Ok(effects)
    }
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
        .map(|entry| (entry.habit_id, *entry))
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
        if !found.insert(entry.habit_id) {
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
                .find(|node| node.child_by_field_name("recurrence").is_some())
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
    entry: &HabitSeriesEntry,
) -> Result<String, WorkspaceError> {
    let properties = master_properties(source, uid);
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

fn master_properties(source: &str, uid: &str) -> BTreeMap<String, Vec<Range<usize>>> {
    // The caller has already parsed and checked that this resource has one
    // VEVENT master. Walk physical spans only to keep its other bytes intact.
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
                    if !properties.contains_key("RECURRENCE-ID")
                        && properties
                            .get("UID")
                            .and_then(|spans: &Vec<Range<usize>>| spans.first())
                            .and_then(|span| read_property(&source[span.clone()]).ok())
                            .is_some_and(|property| property.value() == uid)
                    {
                        return properties;
                    }
                    properties.clear();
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
    BTreeMap::new()
}

fn apply_patches(source: &str, mut patches: Vec<(Range<usize>, String)>) -> String {
    patches.sort_unstable_by_key(|(span, _)| std::cmp::Reverse(span.start));
    let mut updated = source.to_owned();
    for (span, replacement) in patches {
        updated.replace_range(span, &replacement);
    }
    updated
}
