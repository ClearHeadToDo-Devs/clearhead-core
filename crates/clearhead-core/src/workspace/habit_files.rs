//! File-role semantics shared by assembly, lint and editor diagnostics.
use super::action_files::{ActionFileRole, classify_action_file};
use super::actions::{LintDiagnostic, ParsedDocument};
use crate::domain::{Action, Habit, collect_subtree_ids};
use chrono::{DateTime, FixedOffset};
use std::path::Path;

pub fn habits_from_actions(actions: &[Action]) -> Vec<Habit> {
    actions
        .iter()
        .filter(|action| action.parent_id.is_none())
        .map(|root| habit_from_root(root, actions))
        .collect()
}

pub(super) fn habit_from_root(root: &Action, actions: &[Action]) -> Habit {
    let ids = collect_subtree_ids(actions, root.id);
    let mut definition = root.clone();
    let recurrence_rule = definition
        .recurrence_rule
        .take()
        .unwrap_or_default()
        .trim()
        .to_string();
    let (template, description) = super::calendar::ics::parse_description_directives(
        definition.description.as_deref().unwrap_or(""),
    );
    definition.description = description;
    Habit {
        definition,
        recurrence_rule,
        template,
        children: actions
            .iter()
            .filter(|a| a.id != root.id && ids.contains(&a.id))
            .cloned()
            .collect(),
    }
}

/// Recurrence in a named template is invalid regardless of the template's filename.
/// Both file linting and generation consume this check.
pub fn template_recurrence_diagnostics(
    doc: &ParsedDocument,
) -> impl Iterator<Item = LintDiagnostic> + '_ {
    doc.actions
        .iter()
        .filter_map(|action| template_step_recurrence(doc, action, true))
}

pub(super) fn template_step_recurrence(
    doc: &ParsedDocument,
    action: &Action,
    named: bool,
) -> Option<LintDiagnostic> {
    action.recurrence_rule.as_ref()?;
    let message = if named {
        "recurrence is not valid in a named template"
    } else {
        "recurrence is only valid on Habit roots"
    };
    Some(LintDiagnostic::error(
        "E002",
        message.into(),
        doc.source_map
            .get(&action.id)
            .map(|source| source.root)
            .unwrap_or_default(),
    ))
}

/// W019: an open Habit whose rule ends (`COUNT` or `UNTIL`) has no slot
/// after `now`; an endless rule always has one. A file cannot see its
/// sidecar's EXDATE and RDATE, so this reads the rule and anchor alone.
fn rule_has_run_out(habit: &Habit, now: &DateTime<FixedOffset>) -> bool {
    let rule = habit.recurrence_rule.to_ascii_uppercase();
    let ends = rule
        .split(';')
        .any(|part| part.starts_with("COUNT=") || part.starts_with("UNTIL="));
    if !ends || habit.definition.state.is_terminal() {
        return false;
    }
    let Some(planned) = habit.definition.planned else {
        return false;
    };
    crate::domain::habit_recurrence::HabitSchedule::new(planned.start, &rule, None, &[], &[])
        .and_then(|schedule| schedule.slots(now))
        .is_ok_and(|mut slots| slots.all(|(arrived, _)| arrived))
}

/// Semantic diagnostics never turn syntactically valid R: into parser recovery.
/// `now` is the host's clock, for rules that depend on the date (W019).
pub fn lint_action_file(
    doc: &ParsedDocument,
    path: &Path,
    now: &DateTime<FixedOffset>,
) -> Vec<LintDiagnostic> {
    let template =
        super::action_files::resource_role(path) == super::action_files::ResourceRole::Template;
    let habits = !template
        && matches!(
            classify_action_file(path),
            Some((_, ActionFileRole::Habits))
        );
    let range = |id| {
        doc.source_map
            .get(&id)
            .map(|source| source.root)
            .unwrap_or_default()
    };
    let mut diagnostics = Vec::new();
    if template || habits {
        for action in &doc.actions {
            if doc
                .source_map
                .get(&action.id)
                .is_some_and(|source| source.is_id_generated)
            {
                diagnostics.push(LintDiagnostic::warning(
                    "habit-id-missing",
                    "persist Habit and template-step ids before stamping".into(),
                    range(action.id),
                ));
            }
        }
    }
    if template {
        diagnostics.extend(template_recurrence_diagnostics(doc));
        return diagnostics;
    }
    if !habits {
        for action in doc.actions.iter().filter(|a| a.recurrence_rule.is_some()) {
            diagnostics.push(LintDiagnostic::warning(
                "habit-scope",
                "R: belongs in the charter's .habits.actions file; source rule retained".into(),
                range(action.id),
            ));
        }
        return diagnostics;
    }
    for habit in habits_from_actions(&doc.actions) {
        let root_range = range(habit.definition.id);
        if let Err(error) = habit.validate() {
            diagnostics.push(LintDiagnostic::error("E002", error, root_range));
        }
        if rule_has_run_out(&habit, now) {
            diagnostics.push(LintDiagnostic::warning(
                "W019",
                "the Habit's rule has run out; complete it, or extend its UNTIL or COUNT (W019)"
                    .into(),
                root_range,
            ));
        }
        if habit.template.is_some() && !habit.children.is_empty() {
            diagnostics.push(LintDiagnostic::warning(
                "habit-template-shadowed",
                "inline children win over the named template".into(),
                root_range,
            ));
        }
        diagnostics.extend(
            habit
                .children
                .iter()
                .filter_map(|action| template_step_recurrence(doc, action, false)),
        );
    }
    diagnostics
}
