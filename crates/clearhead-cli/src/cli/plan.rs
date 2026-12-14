use anyhow::Context;
use std::io::IsTerminal;
use std::path::{Path, PathBuf};
use tracing::{debug, info};

use crate::argparser;
use crate::cli::{CommandContext, try_emit};
use clearhead_cli::telemetry::TelemetryEvent;

/// Find the index at which to insert a child action so it appears immediately
/// after the last existing descendant of `parent_id`.
///
/// Walks forward from the parent's position, collecting all actions whose
/// ancestor chain leads back to `parent_id`. Returns the index after the last
/// one, or `actions.len()` if the parent is not found.
#[cfg(test)]
fn insert_index_after_descendants(
    actions: &[clearhead_cli::Action],
    parent_id: uuid::Uuid,
) -> usize {
    let parent_idx = match actions.iter().position(|a| a.id == parent_id) {
        Some(idx) => idx,
        None => return actions.len(),
    };

    let mut descendant_ids: std::collections::HashSet<uuid::Uuid> =
        std::collections::HashSet::from([parent_id]);
    let mut last = parent_idx;

    for (offset, action) in actions[parent_idx + 1..].iter().enumerate() {
        if action
            .parent_id
            .is_some_and(|pid| descendant_ids.contains(&pid))
        {
            descendant_ids.insert(action.id);
            last = parent_idx + 1 + offset;
        }
    }

    last + 1
}

/// The canonical machine key for a charter — alias if present, otherwise title.
///
/// `charter.parent` always stores a machine key, so this is the right value to
/// use for any identity comparison or graph edge.
fn charter_key(charter: &clearhead_core::Charter) -> &str {
    charter.alias.as_deref().unwrap_or(&charter.title)
}

/// Returns the key name used in the workspace graph for a charter (owned).
fn charter_graph_name(charter: &clearhead_core::Charter) -> String {
    charter_key(charter).to_string()
}

/// All charters whose `parent` field matches `parent_key` (case-insensitive).
fn direct_children<'a>(
    charters: &'a [clearhead_core::Charter],
    parent_key: &str,
) -> Vec<&'a clearhead_core::Charter> {
    charters
        .iter()
        .filter(|c| {
            c.parent
                .as_deref()
                .map(|p| p.eq_ignore_ascii_case(parent_key))
                .unwrap_or(false)
        })
        .collect()
}

/// Collect the charter matching `root_key` plus all descendants (transitively).
///
/// Uses machine keys throughout — `charter.parent` always stores a machine key,
/// never a display title. A `visited` set guards against cyclic parent data.
fn collect_charter_tree(
    charters: &[clearhead_core::Charter],
    root_key: &str,
) -> Vec<clearhead_core::Charter> {
    let mut result = Vec::new();
    let mut queue = vec![root_key.to_string()];
    let mut visited = std::collections::HashSet::new();

    while let Some(current) = queue.pop() {
        if !visited.insert(current.clone()) {
            continue;
        }
        if let Some(node) = charters
            .iter()
            .find(|c| charter_key(c).eq_ignore_ascii_case(&current))
        {
            result.push(node.clone());
        }
        for child in direct_children(charters, &current) {
            queue.push(charter_key(child).to_string());
        }
    }
    result
}

fn parse_calendar_resource(
    resource: &clearhead_cli::filesystem::CalendarResource,
) -> anyhow::Result<Vec<clearhead_core::ICSPlan>> {
    let source = std::str::from_utf8(&resource.bytes).with_context(|| {
        format!(
            "Calendar resource '{}' is not UTF-8",
            resource.path.display()
        )
    })?;
    Ok(clearhead_core::workspace::calendar::ics::parse_ics(
        source,
        &resource.relative_path,
    )?)
}

pub fn read_plans(
    ctx: &CommandContext,
    format: &Option<argparser::OutputMode>,
    charter: &Option<String>,
    recursive: bool,
    file: &Option<std::path::PathBuf>,
    _stdio: bool,
    _table_options: &argparser::CliTableOptions,
) -> anyhow::Result<()> {
    let plans: Vec<(String, clearhead_core::Plan)> = if let Some(path) = file {
        let charter_name = path
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or("unknown")
            .to_string();
        clearhead_cli::filesystem::read_ics_file(path)?
            .into_iter()
            .map(|plan| (charter_name.clone(), plan.plan))
            .collect()
    } else {
        let entries = ctx.collect_plan_files()?;

        let allowed: Option<std::collections::HashSet<String>> = if let Some(query) = charter {
            let model = ctx.load_model()?;
            let found = crate::cli::charter::resolve_charter(&model.charters, query)?
                .ok_or_else(|| anyhow::anyhow!("No charter found matching '{}'", query))?;
            let key = charter_graph_name(found);
            let names = if recursive {
                collect_charter_tree(&model.charters, &key)
                    .iter()
                    .map(|c| charter_key(c).to_lowercase())
                    .collect()
            } else {
                std::iter::once(key.to_lowercase()).collect()
            };
            Some(names)
        } else {
            None
        };

        let mut result = Vec::new();
        for entry in entries {
            if let Some(ref allowed) = allowed
                && !allowed.contains(&entry.charter_name.to_lowercase())
            {
                continue;
            }
            match parse_calendar_resource(&entry) {
                Ok(plans) => result.extend(
                    plans
                        .into_iter()
                        .map(|plan| (entry.charter_name.clone(), plan.plan)),
                ),
                Err(error) => {
                    eprintln!("Warning: skipping {}: {}", entry.path.display(), error)
                }
            }
        }
        result
    };

    if plans.is_empty() {
        if let Some(query) = charter {
            println!("No plans found for charter '{}'.", query);
        } else {
            println!("No ICS plan files found in workspace.");
        }
        return Ok(());
    }

    match format {
        Some(argparser::OutputMode::JsonLd) => anyhow::bail!(
            "plans have no JSON-LD yet: the application graph does not define recurrence \
             (specifications ontology.md, Recurrence); use --format json"
        ),
        Some(argparser::OutputMode::Json) => {
            // Plans have no canonical actions-schema shape yet; emit plain
            // structured JSON of the domain plans until a plan schema exists.
            let plans: Vec<_> = plans.iter().map(|(_, plan)| plan).collect();
            println!("{}", serde_json::to_string_pretty(&plans)?);
        }
        Some(argparser::OutputMode::Ids) => {
            for (_, plan) in &plans {
                println!("{}", plan.id);
            }
        }
        Some(argparser::OutputMode::Table) => print_plans_table(&plans),
        None if !std::io::stdout().is_terminal() => {
            let plans: Vec<_> = plans.into_iter().map(|(_, plan)| plan).collect();
            print!(
                "{}",
                clearhead_core::plans_to_icalendar_with_component(
                    &plans,
                    ctx.config.plan_component,
                )
            );
        }
        None => print_plans_table(&plans),
    }
    Ok(())
}

fn print_plans_table(plans: &[(String, clearhead_core::Plan)]) {
    use comfy_table::{Cell, Table};

    let mut table = Table::new();
    table.set_header(vec!["name", "charter", "dtstart", "recurrence"]);
    for (charter_name, plan) in plans {
        let dtstart = plan
            .dtstart
            .map(|dt| dt.format("%Y-%m-%d %H:%M").to_string())
            .unwrap_or_else(|| "—".to_string());
        let recurrence = plan
            .recurrence
            .as_ref()
            .map(|r| r.frequency.to_lowercase())
            .unwrap_or_else(|| "—".to_string());
        table.add_row(vec![
            Cell::new(&plan.name),
            Cell::new(charter_name),
            Cell::new(&dtstart),
            Cell::new(&recurrence),
        ]);
    }
    println!("{}", table);
}

pub fn show_plan(
    ctx: &CommandContext,
    query: &str,
    file: &Option<std::path::PathBuf>,
    _format: &Option<argparser::OutputMode>,
    _table_options: &argparser::CliTableOptions,
) -> anyhow::Result<()> {
    debug!(query = %query, "Executing Show Plan");

    let candidates: Vec<(String, clearhead_core::Plan)> = if let Some(path) = file {
        let charter_name = path
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or("unknown")
            .to_string();
        clearhead_cli::filesystem::read_ics_file(path)?
            .into_iter()
            .map(|plan| (charter_name.clone(), plan.plan))
            .collect()
    } else {
        let entries = ctx.collect_plan_files()?;
        let mut result = Vec::new();
        for entry in entries {
            match parse_calendar_resource(&entry) {
                Ok(plans) => result.extend(
                    plans
                        .into_iter()
                        .map(|plan| (entry.charter_name.clone(), plan.plan)),
                ),
                Err(error) => {
                    eprintln!("Warning: skipping {}: {}", entry.path.display(), error)
                }
            }
        }
        result
    };

    let plan_refs: Vec<&clearhead_core::Plan> = candidates.iter().map(|(_, plan)| plan).collect();
    let index = find_plan_match_pos(&plan_refs, query)?
        .ok_or_else(|| anyhow::anyhow!("No plan found matching '{}'", query))?;
    let (charter_name, plan) = candidates
        .into_iter()
        .nth(index)
        .expect("selected Plan index comes from candidates");

    println!(
        "{}",
        crate::display::render_plan_detail(&plan, &charter_name)
    );
    Ok(())
}

fn resolve_plans_dir(
    ctx: &CommandContext,
    file: &Option<PathBuf>,
    charter: &Option<String>,
) -> anyhow::Result<PathBuf> {
    if let Some(path) = file {
        return Ok(path.clone());
    }

    let plans_root = ctx.plans_root();
    let charter_root = clearhead_cli::filesystem::charter_root(&ctx.data_dir);

    let charters = ctx.load_charters()?;
    if let Some(query) = charter {
        let charter = resolve_markdown_charter(&charters, query)?
            .ok_or_else(|| anyhow::anyhow!("No charter found matching '{query}'"))?;
        return Ok(plans_root.join(&charter.plans_dir));
    }

    let default_actions = ctx.resolve_action_file(None);
    let relative = default_actions
        .strip_prefix(&charter_root)
        .unwrap_or(default_actions.as_path());
    let charter = charters
        .iter()
        .find(|charter| charter.actions_file.as_deref() == Some(relative))
        .ok_or_else(|| {
            anyhow::anyhow!(
                "No charter owns default action file '{}'; initialize or create the charter first",
                default_actions.display()
            )
        })?;
    Ok(plans_root.join(&charter.plans_dir))
}

fn load_plan_file(path: &Path) -> anyhow::Result<Vec<clearhead_core::Plan>> {
    if path.exists() {
        Ok(clearhead_cli::filesystem::read_ics_file(path)
            .map(|plans| plans.into_iter().map(|plan| plan.plan).collect())?)
    } else {
        Ok(Vec::new())
    }
}

fn charter_stem_from_source(source: &Path) -> anyhow::Result<String> {
    let stem = source
        .file_stem()
        .and_then(|value| value.to_str())
        .ok_or_else(|| anyhow::anyhow!("Cannot derive charter name from '{}'", source.display()))?;
    Ok(clearhead_core::slugify(stem))
}

fn save_plan_file(
    ctx: &CommandContext,
    path: &Path,
    plan: &clearhead_core::Plan,
) -> anyhow::Result<()> {
    clearhead_cli::filesystem::write_plan_file(&ctx.data_dir, path, plan, ctx.config.plan_component)
        .with_context(|| format!("Failed to write plan file '{}'", path.display()))
}

fn find_plan_for_mutation(
    ctx: &CommandContext,
    file: &Option<PathBuf>,
    query: &str,
) -> anyhow::Result<(PathBuf, clearhead_core::Plan)> {
    let files = if let Some(path) = file {
        vec![path.clone()]
    } else {
        ctx.collect_plan_files()?
            .into_iter()
            .map(|entry| entry.path)
            .collect()
    };

    let mut candidates = Vec::new();
    for path in files {
        for plan in load_plan_file(&path)? {
            candidates.push((path.clone(), plan));
        }
    }
    let plan_refs: Vec<&clearhead_core::Plan> = candidates.iter().map(|(_, plan)| plan).collect();
    let index = find_plan_match_pos(&plan_refs, query)?
        .ok_or_else(|| anyhow::anyhow!("No plan found matching '{}'", query))?;
    Ok(candidates
        .into_iter()
        .nth(index)
        .expect("selected Plan index comes from candidates"))
}

fn find_plan_match_pos<T>(plans: &[T], query: &str) -> anyhow::Result<Option<usize>>
where
    T: std::borrow::Borrow<clearhead_core::Plan> + clearhead_core::ReferenceEntity,
{
    match clearhead_core::select_argument_reference(plans, query)? {
        clearhead_core::ReferenceSelection::Unique { index, .. } => Ok(Some(index)),
        clearhead_core::ReferenceSelection::Ambiguous { indices, .. } => {
            let candidates = indices
                .into_iter()
                .map(|index| plans[index].borrow().id.to_string())
                .collect::<Vec<_>>()
                .join(", ");
            anyhow::bail!(
                "Ambiguous Plan reference '{}'; candidates: {}",
                query,
                candidates
            )
        }
        clearhead_core::ReferenceSelection::NotFound if clearhead_core::is_uuid_argument(query) => {
            Ok(None)
        }
        clearhead_core::ReferenceSelection::NotFound => {
            let query_lower = query.to_lowercase();
            Ok(plans.iter().position(|candidate| {
                let plan = candidate.borrow();
                plan.external_id.as_deref().is_some_and(|uid| {
                    uid.eq_ignore_ascii_case(query) || uid.to_lowercase().contains(&query_lower)
                }) || plan.name.to_lowercase().contains(&query_lower)
            }))
        }
    }
}

fn resolve_markdown_charter<'a>(
    charters: &'a [clearhead_core::MarkdownCharter],
    query: &str,
) -> anyhow::Result<Option<&'a clearhead_core::MarkdownCharter>> {
    super::action::resolve_markdown_charter(charters, query)
}

pub fn complete_plan(
    ctx: &CommandContext,
    query: &str,
    file: &Option<std::path::PathBuf>,
    dry_run: bool,
) -> anyhow::Result<()> {
    let _ = (ctx, query, file, dry_run);
    anyhow::bail!(
        "Plans are schedules and do not have completion state; use `complete action` for actions"
    )
}

pub fn delete_plan(
    ctx: &CommandContext,
    query: &str,
    file: &Option<PathBuf>,
    dry_run: bool,
) -> anyhow::Result<()> {
    let (input_file, plan) = find_plan_for_mutation(ctx, file, query)?;
    debug!(query = %query, input_file = %input_file.display(), dry_run = dry_run, "Executing Delete Plan");

    if dry_run {
        println!(
            "{}",
            clearhead_core::plans_to_icalendar_with_component(&[plan], ctx.config.plan_component,)
        );
    } else {
        clearhead_cli::filesystem::delete_plan_file(&ctx.data_dir, &input_file)
            .with_context(|| format!("Failed to delete plan file '{}'", input_file.display()))?;

        try_emit(
            &plan.id,
            TelemetryEvent::PlanDeleted {
                name: plan.name.clone(),
            },
        );

        info!(name = %plan.name, id = %plan.id, "Plan deleted successfully");
    }
    Ok(())
}

pub fn archive_plans(
    _ctx: &CommandContext,
    _scope: &Option<String>,
    _file: &Option<PathBuf>,
    _dry_run: bool,
) -> anyhow::Result<()> {
    anyhow::bail!(
        "Plans are externally-owned schedules and are not archived; use `delete plan` to remove a schedule and manage its actions explicitly"
    )
}

pub fn import_plans(
    ctx: &CommandContext,
    source: &Path,
    charter: &Option<String>,
    overwrite: bool,
    dry_run: bool,
) -> anyhow::Result<()> {
    let plans = load_plan_file(source)?;
    if plans.is_empty() {
        println!("No iCalendar schedules found in {}", source.display());
        return Ok(());
    }

    let target_charter = if let Some(charter) = charter {
        charter.clone()
    } else {
        charter_stem_from_source(source)?
    };

    let plans_dir = resolve_plans_dir(ctx, &None, &Some(target_charter.clone()))?;
    let mut imported = 0usize;
    let mut overwritten = 0usize;

    for plan in plans {
        let target_path = plans_dir.join(clearhead_core::plan_file_name(&plan));
        if target_path.exists() && !overwrite {
            anyhow::bail!(
                "Import would overwrite existing plan file '{}'; re-run with --overwrite",
                target_path.display()
            );
        }

        if dry_run {
            println!("Would import '{}' to {}", plan.name, target_path.display());
        } else {
            if target_path.exists() {
                overwritten += 1;
            }
            save_plan_file(ctx, &target_path, &plan)?;
        }
        imported += 1;
    }

    if dry_run {
        println!(
            "Would import {} plan(s) into charter '{}'",
            imported, target_charter
        );
    } else {
        info!(count = imported, overwritten = overwritten, charter = %target_charter, source = %source.display(), "Plans imported");
        println!(
            "Imported {} plan(s) into charter '{}' ({} overwritten)",
            imported, target_charter, overwritten
        );
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use clearhead_cli::Action;
    use uuid::Uuid;

    fn action(id: Uuid, parent_id: Option<Uuid>) -> Action {
        Action {
            id,
            parent_id,
            name: id.to_string(),
            ..Default::default()
        }
    }

    #[test]
    fn insert_after_last_descendant_with_no_children() {
        let parent = Uuid::new_v4();
        let sibling = Uuid::new_v4();
        // [parent, sibling] — sibling is not a descendant of parent
        let actions = vec![action(parent, None), action(sibling, None)];
        // child should go at index 1 (immediately after parent, before sibling)
        assert_eq!(insert_index_after_descendants(&actions, parent), 1);
    }

    #[test]
    fn insert_after_last_descendant_skips_existing_children() {
        let parent = Uuid::new_v4();
        let child = Uuid::new_v4();
        let sibling = Uuid::new_v4();
        // [parent, child, sibling]
        let actions = vec![
            action(parent, None),
            action(child, Some(parent)),
            action(sibling, None),
        ];
        // new child should go at index 2 (after existing child, before sibling)
        assert_eq!(insert_index_after_descendants(&actions, parent), 2);
    }

    #[test]
    fn insert_after_last_descendant_handles_grandchildren() {
        let parent = Uuid::new_v4();
        let child = Uuid::new_v4();
        let grandchild = Uuid::new_v4();
        let sibling = Uuid::new_v4();
        // [parent, child, grandchild, sibling]
        let actions = vec![
            action(parent, None),
            action(child, Some(parent)),
            action(grandchild, Some(child)),
            action(sibling, None),
        ];
        // new child should go at index 3 (after grandchild, before sibling)
        assert_eq!(insert_index_after_descendants(&actions, parent), 3);
    }

    #[test]
    fn insert_after_last_descendant_unknown_parent_appends() {
        let unknown = Uuid::new_v4();
        let actions = vec![action(Uuid::new_v4(), None)];
        assert_eq!(
            insert_index_after_descendants(&actions, unknown),
            actions.len()
        );
    }

    #[test]
    fn missing_uuid_reference_never_name_searches_plans() {
        // An explicit UUID reference that matches no Plan is not found; it
        // must not fall through to the name search, in any scheme case.
        let ghost = Uuid::now_v7();
        let decoy = clearhead_core::Plan {
            id: Uuid::now_v7(),
            name: format!("Notes about #{ghost} and URN:UUID:{ghost}"),
            description: None,
            recurrence: None,
            due_recurrence: None,
            external_id: None,
            template_name: None,
            dtstart: None,
        };
        let plans = vec![&decoy];
        for query in [
            format!("#{ghost}"),
            format!("urn:uuid:{ghost}"),
            format!("URN:UUID:{ghost}"),
            format!("Urn:Uuid:{ghost}"),
        ] {
            assert_eq!(
                find_plan_match_pos(&plans, &query).unwrap(),
                None,
                "{query}"
            );
        }
    }
}
