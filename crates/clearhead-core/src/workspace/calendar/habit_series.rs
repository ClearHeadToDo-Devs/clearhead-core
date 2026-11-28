//! Adapt native Habit masters to the existing per-field calendar merge.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;
use std::path::{Path, PathBuf};

use icalendar::{Component, Event, Property};
use uuid::Uuid;

use crate::domain::Habit;
use crate::reference::ReferenceEntity;
use crate::workspace::WorkspaceError;
use crate::workspace::actions::{parse_tree, parser::escape_name};
use crate::workspace::resource::{Effect, ResourceLocation};

use super::reconcile::{
    OutcomeKind, PlanResourceState, Reconcile, kind, reconcile, reconcile_by, stamp_agreed,
};
use super::sync_store::PlansSyncStore;

const TITLE: &str = "habit_title";
const RULE: &str = "habit_rrule";

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HabitSeriesEntry {
    pub habit_id: Uuid,
    pub name: String,
    pub title: Reconcile<String>,
    pub recurrence: Reconcile<String>,
}

impl HabitSeriesEntry {
    pub(super) fn outcomes(&self) -> [OutcomeKind; 2] {
        [kind(&self.title), kind(&self.recurrence)]
    }

    fn pulls(&self) -> bool {
        self.outcomes().contains(&OutcomeKind::TakeCalendar)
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
}

impl From<&Habit> for SeriesFields {
    fn from(habit: &Habit) -> Self {
        Self {
            title: habit.definition.name.clone(),
            rule: habit.recurrence_rule.clone(),
        }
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
    pub(super) fn create(&mut self, habit: &Habit) {
        self.initial.insert(habit.definition.id, habit.into());
    }

    pub(super) fn observe(
        &mut self,
        habit: &Habit,
        path: &Path,
        resource: &PlanResourceState,
        event: &Event,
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
        proposed.recurrence_rule = rule.trim().to_owned();
        proposed.validate()?;
        self.observed.push(ObservedSeries {
            id: habit.definition.id,
            uid: event.get_uid().ok_or("missing calendar UID")?.to_owned(),
            path: path.to_path_buf(),
            calendar: resource.clone(),
            local: habit.into(),
            peer: SeriesFields {
                title: title.to_owned(),
                rule: proposed.recurrence_rule,
            },
        });
        Ok(())
    }

    pub fn plan(&self, store: &PlansSyncStore) -> Result<Vec<HabitSeriesEntry>, WorkspaceError> {
        let titles = store.field_bases(TITLE)?;
        let rules = store.field_bases(RULE)?;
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
            })
            .filter(|entry| entry.outcomes() != [OutcomeKind::NoOp; 2])
            .collect())
    }

    pub fn pull_paths<'a>(&'a self, entries: &[HabitSeriesEntry]) -> BTreeSet<&'a Path> {
        let pulls: BTreeSet<_> = entries
            .iter()
            .filter(|entry| entry.pulls())
            .map(|entry| entry.habit_id)
            .collect();
        self.observed
            .iter()
            .filter(|series| pulls.contains(&series.id))
            .map(|series| series.path.as_path())
            .collect()
    }

    pub(super) fn prepare(
        self,
        entries: &[HabitSeriesEntry],
        store: &mut PlansSyncStore,
    ) -> Result<Vec<Effect>, WorkspaceError> {
        for (id, fields) in self.initial {
            store.stamp(id, TITLE, &fields.title)?;
            store.stamp(id, RULE, &fields.rule)?;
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
            if entry.pulls() {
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
        let span = properties.get(key).ok_or_else(|| {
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
    Ok(apply_patches(source, patches))
}

fn read_property(source: &str) -> Result<Property, String> {
    icalendar::parser::unfold(source).parse()
}

fn master_properties(source: &str, uid: &str) -> BTreeMap<String, Range<usize>> {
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
                            .and_then(|span: &Range<usize>| {
                                read_property(&source[span.clone()]).ok()
                            })
                            .is_some_and(|property| property.value() == uid)
                    {
                        return properties;
                    }
                    properties.clear();
                }
            }
            _ if event_depth == 1 => {
                properties.insert(key, start..offset);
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
