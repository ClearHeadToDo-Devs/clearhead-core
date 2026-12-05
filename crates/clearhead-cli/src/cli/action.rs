//! Handlers for action commands (expand, complete, cancel, update, read, archive).

use std::collections::HashSet;
use std::io::IsTerminal;
use std::path::{Path, PathBuf};

use anyhow::Context;
use chrono::Local;
use tracing::{info, warn};

use clearhead_cli::filesystem::action_files;
use clearhead_core::{Action, ActionList, ActionState, CharterState, PredecessorRef};

use super::CommandContext;
use super::verb_result::{VerbError, VerbOutcome, canonical_id, emit};

// ============================================================================
// expand actions — ICS schedule → .actions file
// ============================================================================

/// Add a new standalone action to a charter's `.actions` file.
///
/// This is the CLI adapter boundary: each argument corresponds directly to a
/// clap flag before the values are assembled into the domain `Action`.
#[allow(clippy::too_many_arguments)]
pub fn add_action(
    ctx: &CommandContext,
    name: &str,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    parent: &Option<String>,
    priority: Option<u32>,
    state: Option<crate::argparser::ActionStateArg>,
    alias: &Option<String>,
    description: &Option<String>,
    context: &[String],
    predecessor: &[String],
    sequential: bool,
    scheduled_at: &Option<String>,
    dry_run: bool,
) -> anyhow::Result<()> {
    let (actions_path, target_charter) = resolve_acts_target(ctx, charter, file)?;
    // Client-side read: resolve the fuzzy parent query to a stable selector and
    // support the dry-run preview. Core re-reads before delivery and re-resolves
    // the parent there, so this read is never the one that's written against.
    let list =
        action_files::read_actions_in(&ctx.workspace_for_file(&actions_path), &actions_path)?;

    let parent_selector = parent
        .as_deref()
        .map(|query| {
            let query = super::resolver::reference_argument(ctx, query)?;
            let query: &str = &query;
            find_best_match(&list, query, is_open_action)?
                .map(clearhead_core::ActionSelector::from)
                .ok_or_else(|| anyhow::anyhow!("No action found matching parent '{}'", query))
        })
        .transpose()?;

    let new_planned = parse_planned(scheduled_at)?;

    let action = Action {
        name: name.to_string(),
        priority,
        state: state.map(Into::into).unwrap_or(ActionState::NotStarted),
        alias: alias.clone(),
        description: description.clone(),
        contexts: if context.is_empty() {
            None
        } else {
            Some(context.to_vec())
        },
        predecessors: if predecessor.is_empty() {
            None
        } else {
            Some(predecessor_refs(predecessor))
        },
        is_sequential: if sequential { Some(true) } else { None },
        planned: new_planned,
        created_at: Some(clearhead_core::domain::time::Bound::minute(Local::now())),
        ..Default::default()
    };

    if dry_run {
        println!("Would add action '{}' to {}", name, actions_path.display());
        return Ok(());
    }

    let workspace_root = ctx.workspace_for_file(&actions_path);
    let result = clearhead_cli::filesystem::insert_action(
        &workspace_root,
        &actions_path,
        action,
        parent_selector.as_ref(),
    )?;

    info!(id = %result.action_id, name = %name, "Action added");
    warn_if_charter_is_new(target_charter.as_ref(), name);
    emit(&VerbOutcome::Added {
        id: canonical_id(result.action_id),
    });
    Ok(())
}

fn predecessor_refs(references: &[String]) -> Vec<PredecessorRef> {
    references
        .iter()
        .map(|raw_ref| PredecessorRef {
            raw_ref: raw_ref.clone(),
            resolved_uuid: None,
        })
        .collect()
}

/// Resolve the `.actions` file path from a charter query or explicit file path.
fn resolve_acts_target(
    ctx: &CommandContext,
    charter: &Option<String>,
    file: &Option<PathBuf>,
) -> anyhow::Result<(PathBuf, Option<clearhead_core::MarkdownCharter>)> {
    if let Some(path) = file {
        let ws_root = ctx.workspace_for_file(path);
        let charter_root = clearhead_cli::filesystem::charter_root(&ws_root);
        let matched = clearhead_cli::filesystem::load_workspace(&ws_root)?
            .into_iter()
            .find(|mc| charter_targets_file(mc, &charter_root, path));
        return Ok((path.clone(), matched));
    }
    if let Some(query) = charter {
        let (mc, ws_root) = resolve_charter_across_workspaces(ctx, query)?;
        let root = clearhead_cli::filesystem::charter_root(&ws_root);
        // A charter may exist as prose with no actions anchor yet (a fresh
        // charter, or one promoted out of `someday/`). Its identity lives in
        // that document, so derive the anchor the loader would pair with it
        // instead of refusing and making the caller create the file by hand;
        // delivery then materializes it as part of the insert.
        let rel = match mc.actions_file.as_ref() {
            Some(rel) => rel.clone(),
            None => mc
                .md_file
                .as_deref()
                .and_then(clearhead_core::workspace::actions_anchor_for_document)
                .ok_or_else(|| {
                    anyhow::anyhow!(
                        "Charter '{}' has no actions file and no document to derive one from",
                        mc.title
                    )
                })?,
        };
        return Ok((root.join(rel), Some(mc)));
    }

    let primary_charters = ctx.load_charters()?;
    let actionable: Vec<_> = primary_charters
        .iter()
        .filter_map(|mc| mc.actions_file.as_ref().map(|rel| (mc, rel)))
        .collect();

    if actionable.len() == 1 {
        let (mc, rel) = actionable[0];
        let root = clearhead_cli::filesystem::charter_root(&ctx.data_dir);
        return Ok((root.join(rel), Some(mc.clone())));
    }

    let default_path = ctx.resolve_action_file(None);
    if default_path.exists() {
        let root = clearhead_cli::filesystem::charter_root(&ctx.data_dir);
        let matched = primary_charters
            .into_iter()
            .find(|mc| charter_targets_file(mc, &root, &default_path));
        return Ok((default_path, matched));
    }

    anyhow::bail!("Specify --charter <name> or --file <path> to target a charter's actions file")
}

// ============================================================================
// Action lifecycle — complete, cancel, update
// ============================================================================

/// Complete an action in place, optionally cascading through open descendants.
pub fn complete_action(
    ctx: &CommandContext,
    query: &str,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    cascade: bool,
    dry_run: bool,
) -> anyhow::Result<()> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    close_action_in_place(
        ctx,
        query,
        charter,
        file,
        dry_run,
        ActionState::Completed,
        cascade,
    )
}

/// Shared body of `complete`/`cancel`: resolve the target identity, then hand
/// the locked read-plan-apply mutation to core. Only the target state and
/// message wording differ.
fn close_action_in_place(
    ctx: &CommandContext,
    query: &str,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    dry_run: bool,
    closing_state: ActionState,
    cascade: bool,
) -> anyhow::Result<()> {
    let Some((actions_path, open_actions)) =
        find_and_load_actions(ctx, file, charter, query, is_open_action, cascade)?
    else {
        // Not a materialized line in any file — it may be a projected recurring
        // occurrence, acted on by writing a deviation to its master rather than
        // editing a line. Materialized actions always win, so this only runs
        // after the file search comes up empty.
        if try_close_occurrence(ctx, query, closing_state, dry_run)? {
            return Ok(());
        }
        return Err(verb_target_error(ctx, query)?.into());
    };

    let selector = match find_source_state_match(&open_actions, query, is_open_action)? {
        Some(action) => clearhead_core::ActionSelector::from(action),
        None => return Err(verb_target_error(ctx, query)?.into()),
    };
    let workspace_root = ctx.workspace_for_file(&actions_path);
    let (outcome, transaction) = clearhead_cli::filesystem::transition_action_result(
        &workspace_root,
        &actions_path,
        &selector,
        closing_state,
        cascade,
        dry_run,
    )?;
    if dry_run {
        println!("{}", serde_json::to_string(&transaction)?);
    } else {
        emit(&outcome);
    }
    Ok(())
}

/// Close a *projected* recurring occurrence by recording a deviation on its
/// master: `complete` → completed `RECURRENCE-ID` override, `cancel` → `EXDATE`
/// (skip this instance). Returns `Ok(false)` when `query` matches no open
/// projected occurrence, so the caller can fall through to its not-found error.
///
/// Occurrences have no `.actions` line; this is the write half of the
/// operations-uniform / text-editing-not seam. The branch lives here, behind the
/// operation, not in each command.
fn try_close_occurrence(
    ctx: &CommandContext,
    query: &str,
    closing_state: ActionState,
    dry_run: bool,
) -> anyhow::Result<bool> {
    use anyhow::Context;

    let model = ctx.load_model()?; // materialized-only; the present occurrence is a real line
    let occurrences: Vec<&Action> = model
        .all_actions()
        .into_iter()
        .filter(|action| action.external_occurrence_key.is_some())
        .collect();
    let Some(occurrence) = find_best_match(&occurrences, query, is_open_action)?.cloned() else {
        return Ok(false);
    };

    let plan_id = occurrence
        .plan_id
        .context("projected occurrence is missing its plan_id handle")?;
    let key = occurrence
        .external_occurrence_key
        .clone()
        .context("projected occurrence is missing its occurrence key")?;
    let op = match closing_state {
        ActionState::Completed => clearhead_core::OccurrenceOp::Complete { at: Local::now() },
        ActionState::Cancelled => clearhead_core::OccurrenceOp::Skip,
        other => anyhow::bail!("cannot map state {other:?} to an occurrence operation"),
    };

    let files = clearhead_cli::filesystem::apply_occurrence_op_result(
        &ctx.data_dir,
        plan_id,
        &key,
        &op,
        dry_run,
    )?;

    let outcome = match closing_state {
        ActionState::Cancelled => VerbOutcome::Cancelled {
            id: canonical_id(occurrence.id),
            open_children: vec![],
        },
        _ => VerbOutcome::Completed {
            id: canonical_id(occurrence.id),
            open_children: vec![],
        },
    };
    info!(%occurrence.id, %plan_id, "Occurrence deviation written ({:?})", closing_state);
    if dry_run {
        println!(
            "{}",
            serde_json::to_string(
                &clearhead_core::workspace::transaction::TransactionOutcome::DryRun {
                    operations: vec![outcome],
                    files,
                }
            )?
        );
    } else {
        emit(&outcome);
    }
    Ok(true)
}

/// Parse `--scheduled-at` as `@` reads it: a start, or a `start/end` block.
fn parse_planned(
    scheduled_at: &Option<String>,
) -> anyhow::Result<Option<clearhead_core::domain::time::Planned>> {
    scheduled_at
        .as_deref()
        .map(|s| {
            s.parse()
                .map_err(|e| anyhow::anyhow!("Invalid --scheduled-at '{}': {}", s, e))
        })
        .transpose()
}

/// Reschedule a *projected* recurring occurrence by writing a `RECURRENCE-ID`
/// override with a new time — the update-path sibling of [`try_close_occurrence`].
/// A projected occurrence has no line to text-edit, so only reschedule is
/// supported; any other field edit is rejected. Returns `Ok(false)` when `query`
/// matches no open projected occurrence (caller falls through to not-found).
fn try_reschedule_occurrence(
    ctx: &CommandContext,
    query: &str,
    new_scheduled: Option<chrono::DateTime<Local>>,
    other_edits: bool,
    dry_run: bool,
) -> anyhow::Result<bool> {
    use anyhow::Context;

    let model = ctx.load_model()?;
    let occurrences: Vec<&Action> = model
        .all_actions()
        .into_iter()
        .filter(|action| action.external_occurrence_key.is_some())
        .collect();
    let Some(occurrence) = find_best_match(&occurrences, query, is_open_action)?.cloned() else {
        return Ok(false);
    };

    if other_edits {
        anyhow::bail!(
            "a projected recurring occurrence supports only reschedule (--scheduled-at); \
             edit the plan or a materialized action for other fields"
        );
    }
    let Some(scheduled_at) = new_scheduled else {
        anyhow::bail!("nothing to reschedule: pass --scheduled-at for a projected occurrence");
    };

    let plan_id = occurrence
        .plan_id
        .context("projected occurrence is missing its plan_id handle")?;
    let key = occurrence
        .external_occurrence_key
        .clone()
        .context("projected occurrence is missing its occurrence key")?;

    if dry_run {
        println!(
            "Would reschedule occurrence {} to {}",
            occurrence.id,
            scheduled_at.format("%Y-%m-%d %H:%M"),
        );
        return Ok(true);
    }

    clearhead_cli::filesystem::apply_occurrence_op(
        &ctx.data_dir,
        plan_id,
        &key,
        &clearhead_core::OccurrenceOp::Reschedule {
            scheduled_at: Some(scheduled_at),
            scheduled_end: None,
        },
    )?;
    info!(%occurrence.id, %plan_id, "Occurrence rescheduled via deviation");
    emit(&VerbOutcome::Updated {
        id: canonical_id(occurrence.id),
    });
    Ok(true)
}

/// Update an open action's fields.
///
/// Kept explicit at the CLI adapter boundary so flag-to-field wiring remains
/// visible; core receives the assembled `ActionUpdate` value below.
#[allow(clippy::too_many_arguments)]
pub fn update_action(
    ctx: &CommandContext,
    query: &str,
    name: &Option<String>,
    priority: Option<u32>,
    state: Option<crate::argparser::ActionStateArg>,
    scheduled_at: &Option<String>,
    description: &Option<String>,
    append_description: &Option<String>,
    context: &[String],
    predecessor: &[String],
    sequential: bool,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    dry_run: bool,
) -> anyhow::Result<()> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    let new_planned = parse_planned(scheduled_at)?;

    let Some((actions_path, mut open_actions)) =
        find_and_load_open_actions(ctx, file, charter, query)?
    else {
        // Not a materialized line — it may be a projected occurrence, which
        // supports only operations (here: reschedule via a RECURRENCE-ID override).
        let other_edits = name.is_some()
            || priority.is_some()
            || state.is_some()
            || description.is_some()
            || append_description.is_some()
            || !context.is_empty()
            || !predecessor.is_empty()
            || sequential;
        let new_start = clearhead_core::domain::time::planned_start(new_planned.as_ref());
        if try_reschedule_occurrence(ctx, query, new_start, other_edits, dry_run)? {
            return Ok(());
        }
        return Err(verb_target_error(ctx, query)?.into());
    };

    // Client-side read resolves the fuzzy query to a stable selector; core
    // re-reads before delivery and applies the update there.
    let (action_id, selector) = match find_action_mut(&mut open_actions, query)? {
        Some(action) => (action.id, clearhead_core::ActionSelector::from(&*action)),
        None => return Err(verb_target_error(ctx, query)?.into()),
    };

    let update = clearhead_core::ActionUpdate {
        name: name.clone(),
        description: description
            .clone()
            .map(clearhead_core::DescriptionUpdate::Replace)
            .or_else(|| {
                append_description
                    .clone()
                    .map(clearhead_core::DescriptionUpdate::Append)
            }),
        priority,
        state: state.map(Into::into),
        context: if context.is_empty() {
            None
        } else {
            Some(context.to_vec())
        },
        predecessors: if predecessor.is_empty() {
            None
        } else {
            Some(predecessor_refs(predecessor))
        },
        is_sequential: if sequential { Some(true) } else { None },
        planned: new_planned,
        ..Default::default()
    };

    // Fail fast — and honestly under --dry-run — on a terminal state before
    // touching the file. Core enforces the same rule at its boundary.
    if let Some(state) = clearhead_core::disallowed_terminal_update(&update) {
        anyhow::bail!(
            "cannot set state to {state:?} via update; use complete/cancel, \
             which close the selected action in place"
        );
    }

    if dry_run {
        println!("Would update action {}", action_id);
        return Ok(());
    }

    let workspace_root = ctx.workspace_for_file(&actions_path);
    let result = clearhead_cli::filesystem::update_action(
        &workspace_root,
        &actions_path,
        &selector,
        update,
        Local::now(),
    )?;
    info!(action_id = %result.action_id, "Action updated");
    emit(&VerbOutcome::Updated {
        id: canonical_id(result.action_id),
    });
    Ok(())
}

/// Delete an action from the workspace (open or closed).
pub fn delete_action(
    ctx: &CommandContext,
    query: &str,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    dry_run: bool,
) -> anyhow::Result<()> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    // Try open actions first, then completed.
    let action_files: Vec<PathBuf> = if let Some(path) = file {
        vec![path.clone()]
    } else if let Some(charter_query) = charter {
        let (mc, ws_root) = resolve_charter_across_workspaces(ctx, charter_query)?;
        let rel = mc.actions_file.as_ref().ok_or_else(|| {
            anyhow::anyhow!("Charter '{}' has no associated actions file", mc.title)
        })?;
        vec![clearhead_cli::filesystem::charter_root(&ws_root).join(rel)]
    } else {
        let mut all = Vec::new();
        for (_, ws_dir) in ctx.workspace_dirs() {
            let files = clearhead_cli::filesystem::list_action_files(&ws_dir)
                .with_context(|| format!("Failed to list workspace '{}'", ws_dir.display()))?;
            all.extend(files);
        }
        all
    };

    for actions_path in &action_files {
        // Resolve the target in the active file first, then the completed file —
        // delete reaches an action wherever it lives. Either way the mutation is
        // handed to core, which re-resolves before delivery, cascades the subtree
        // in the owning file, and prunes the matching sidecar entries.
        let open =
            action_files::read_actions_in(&ctx.workspace_for_file(actions_path), actions_path)?;
        let resolved = match find_best_match(&open, query, |_| true)? {
            Some(action) => Some((
                clearhead_core::ActionSelector::from(action),
                clearhead_core::collect_subtree_ids(&open, action.id),
            )),
            None => {
                let completed_path = action_files::completed_actions_path(actions_path);
                let closed = action_files::read_actions_in(
                    &ctx.workspace_for_file(&completed_path),
                    &completed_path,
                )?;
                find_best_match(&closed, query, |_| true)?.map(|action| {
                    (
                        clearhead_core::ActionSelector::from(action),
                        clearhead_core::collect_subtree_ids(&closed, action.id),
                    )
                })
            }
        };

        let Some((selector, subtree_ids)) = resolved else {
            continue;
        };

        if dry_run {
            println!(
                "Would delete action {} (+{} children)",
                selector.id,
                subtree_ids.len().saturating_sub(1),
            );
            return Ok(());
        }

        let workspace_root = ctx.workspace_for_file(actions_path);
        let result =
            clearhead_cli::filesystem::delete_action(&workspace_root, actions_path, &selector)?;
        let children = result.deleted_count.saturating_sub(1);
        info!(
            action_id = %result.action_id,
            children,
            from_completed = result.from_completed,
            "Action subtree deleted"
        );
        emit(&VerbOutcome::Deleted {
            id: canonical_id(result.action_id),
            children,
        });
        return Ok(());
    }

    anyhow::bail!("No action found matching '{}'", query)
}

/// Cancel an action in place, optionally cascading through open descendants.
pub fn cancel_action(
    ctx: &CommandContext,
    query: &str,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    cascade: bool,
    dry_run: bool,
) -> anyhow::Result<()> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    close_action_in_place(
        ctx,
        query,
        charter,
        file,
        dry_run,
        ActionState::Cancelled,
        cascade,
    )
}

/// Reopen in place, optionally expanding a cascade of single transitions.
/// Archived lines are storage, not reopen targets.
pub fn reopen_action(
    ctx: &CommandContext,
    query: &str,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    cascade: bool,
    dry_run: bool,
) -> anyhow::Result<()> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    if let Some((path, actions)) =
        find_and_load_actions(ctx, file, charter, query, is_closed_action, false)?
        && let Some(action) = find_source_state_match(&actions, query, is_closed_action)?
    {
        let (outcome, transaction) = clearhead_cli::filesystem::transition_action_result(
            &ctx.workspace_for_file(&path),
            &path,
            &clearhead_core::ActionSelector::from(action),
            ActionState::NotStarted,
            cascade,
            dry_run,
        )?;
        if dry_run {
            println!("{}", serde_json::to_string(&transaction)?);
        } else {
            emit(&outcome);
        }
        return Ok(());
    }
    if let Some((_, completed)) = find_and_load_completed_actions(ctx, file, charter, query)?
        && let Some(action) = find_best_match(&completed, query, |_| true)?
    {
        return Err(VerbError::Archived {
            query: query.to_string(),
            id: canonical_id(action.id),
            root: canonical_id(clearhead_core::workspace::transaction::tree_root(
                &completed, action.id,
            )),
        }
        .into());
    }
    Err(reopen_target_error(ctx, query)?.into())
}

/// Move one root tree, without conflating storage with closure.
pub fn move_action(
    ctx: &CommandContext,
    query: &str,
    charter: &Option<String>,
    file: &Option<PathBuf>,
    mode: clearhead_core::workspace::action_lifecycle::MoveMode,
    dry_run: bool,
) -> anyhow::Result<()> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    let mut found = if mode.unarchive {
        find_and_load_completed_actions(ctx, file, charter, query)?
    } else {
        find_and_load_open_actions(ctx, file, charter, query)?
    };
    let has_source_match = match &found {
        Some((_, actions)) => find_best_match(actions, query, |_| true)?.is_some(),
        None => false,
    };
    if !has_source_match {
        found = if mode.unarchive {
            find_and_load_open_actions(ctx, file, charter, query)?
        } else {
            find_and_load_completed_actions(ctx, file, charter, query)?
        };
    }
    let Some((path, actions)) = found else {
        anyhow::bail!("action not found: {query}");
    };
    let action = find_best_match(&actions, query, |_| true)?
        .ok_or_else(|| anyhow::anyhow!("action not found: {query}"))?;
    let (result, id, files) = clearhead_cli::filesystem::move_action(
        &ctx.workspace_for_file(&path),
        &path,
        &clearhead_core::ActionSelector::from(action),
        mode,
        dry_run,
    )?;
    let operation = serde_json::json!({
        "kind": if mode.unarchive { "unarchived" } else { "archived" },
        "id": canonical_id(id),
        "count": result.archived_count,
    });
    println!(
        "{}",
        serde_json::json!({
            "kind": if dry_run { "dry-run" } else { "committed" },
            "operations": [operation],
            "files": files,
        })
    );
    Ok(())
}

/// Locate the `.completed.actions` file holding a match for `query` and return
/// its source `.actions` path alongside the loaded completed list. Mirrors
/// [`find_and_load_open_actions`] but consults completed history: an explicit
/// `--file`/`--charter` names the *active* file, whose completed sibling is
/// read; otherwise every workspace is scanned.
fn find_and_load_completed_actions(
    ctx: &CommandContext,
    file: &Option<PathBuf>,
    charter: &Option<String>,
    query: &str,
) -> anyhow::Result<Option<(PathBuf, ActionList)>> {
    if let Some(path) = file {
        let completed = read_completed_sibling(&ctx.workspace_for_file(path), path)?;
        return Ok(Some((path.clone(), completed)));
    }
    if let Some(charter_query) = charter {
        let (mc, ws_root) = resolve_charter_across_workspaces(ctx, charter_query)?;
        let rel = mc.actions_file.as_ref().ok_or_else(|| {
            anyhow::anyhow!("Charter '{}' has no associated actions file", mc.title)
        })?;
        let path = clearhead_cli::filesystem::charter_root(&ws_root).join(rel);
        let completed = read_completed_sibling(&ws_root, &path)?;
        return Ok(Some((path, completed)));
    }
    for (_, ws_dir) in ctx.workspace_dirs() {
        match find_act_in_completed_files(&ws_dir, query) {
            Ok(Some(found)) => return Ok(Some(found)),
            Ok(None) => {}
            Err(e) if ws_dir == ctx.data_dir => return Err(e),
            Err(_) => {}
        }
    }
    Ok(None)
}

/// Build the typed error for a `reopen` whose query matched nothing in the
/// completed history — the mirror of [`verb_target_error`]. An open match means
/// the action is already in the desired live state (`AlreadyOpen`, branchable by
/// an idempotent loop); no match anywhere is `NotFound`.
fn reopen_target_error(ctx: &CommandContext, query: &str) -> anyhow::Result<VerbError> {
    for (_, ws_dir) in ctx.workspace_dirs() {
        let open_files = clearhead_cli::filesystem::list_action_files(&ws_dir).unwrap_or_default();
        for path in &open_files {
            let Ok(actions) = action_files::read_actions_in(&ws_dir, path) else {
                continue;
            };
            if let Some(action) = find_best_match(&actions, query, is_open_action)? {
                return Ok(VerbError::AlreadyOpen {
                    id: canonical_id(action.id),
                    state: format!("{:?}", action.state),
                    query: query.to_string(),
                });
            }
        }
    }
    Ok(VerbError::NotFound {
        query: query.to_string(),
    })
}

/// Read the `.completed.actions` sibling of an active `.actions` path, treating
/// a missing history as empty.
fn read_completed_sibling(root: &Path, actions_path: &Path) -> anyhow::Result<ActionList> {
    let completed_path = clearhead_core::completed_actions_path(actions_path);
    if completed_path.exists() {
        Ok(action_files::read_actions_in(root, &completed_path)?)
    } else {
        Ok(ActionList::new())
    }
}

/// Scan each active file's completed sibling for a terminal action matching
/// `query`; return the *active* source path (what the reopen move writes back
/// into) and the loaded completed list. `Ok(None)` when nothing matches.
fn find_act_in_completed_files(
    data_dir: &Path,
    query: &str,
) -> anyhow::Result<Option<(PathBuf, ActionList)>> {
    let paths = clearhead_cli::filesystem::list_action_files(data_dir)
        .context("Failed to list workspace")?;
    let mut loaded = Vec::with_capacity(paths.len());
    for path in paths {
        let completed = read_completed_sibling(data_dir, &path)?;
        if !completed.is_empty() {
            loaded.push((path, completed));
        }
    }

    let candidates: Vec<&Action> = loaded
        .iter()
        .flat_map(|(_, actions)| actions.iter())
        .collect();
    let Some(target_id) =
        find_best_match(&candidates, query, is_closed_action)?.map(|action| action.id)
    else {
        return Ok(None);
    };

    Ok(loaded
        .into_iter()
        .find(|(_, actions)| actions.iter().any(|action| action.id == target_id)))
}

// ============================================================================
// read actions
// ============================================================================

/// List actions, optionally filtered by charter, plan name, and/or context tags.
#[allow(clippy::too_many_arguments)]
pub fn read_actions_cmd(
    ctx: &CommandContext,
    format: Option<crate::argparser::OutputMode>,
    plan_filter: Option<&str>,
    charter_filter: Option<&str>,
    context_filter: &[String],
    open_only: bool,
    states: &[crate::argparser::ActionStateArg],
    file: &Option<PathBuf>,
) -> anyhow::Result<()> {
    let charter_acts_file: Option<PathBuf> = if let Some(query) = charter_filter {
        let (mc, ws_root) = resolve_charter_across_workspaces(ctx, query)?;
        let root = clearhead_cli::filesystem::charter_root(&ws_root);
        // A quarantined actions file leaves the loaded charter without one;
        // derive its anchor so the read refuses with the real reason.
        let rel = mc
            .actions_file
            .clone()
            .or_else(|| {
                mc.md_file
                    .as_deref()
                    .and_then(clearhead_core::workspace::actions_anchor_for_document)
                    .filter(|rel| root.join(rel).exists())
            })
            .ok_or_else(|| {
                anyhow::anyhow!("Charter '{}' has no associated actions file", mc.title)
            })?;
        Some(root.join(rel))
    } else {
        None
    };
    let effective_file = charter_acts_file.as_ref().or(file.as_ref()).cloned();

    let wc = ctx.workspace_config();
    let search_all_workspaces = effective_file.is_none()
        && (ctx.workspace_filter.is_some() || !wc.additional_workspaces.is_empty());
    let multi_ws = effective_file.is_none() && ctx.workspace_dirs().len() > 1;

    // Pre-expand context filter tags downward (general → specific) so ActionFilter::matches
    // can do a simple set-membership check. Filtering by "computer" will match actions
    // tagged "terminal" or "neovim" because those are descendants of "computer".
    let expanded_context_tags: Vec<String> = context_filter
        .iter()
        .flat_map(|t| wc.descendants_and_self(t))
        .collect();
    if let Some(plan) = plan_filter {
        clearhead_core::require_uuid_reference(plan)?;
    }
    let action_filter = clearhead_core::ActionFilter {
        open_only,
        states: states.iter().map(|s| (*s).into()).collect(),
        context_tags: expanded_context_tags,
        plan_ref: plan_filter.map(String::from),
    };

    // ws_actions drives non-TTY output (DSL, JSON, table). collect open_only early as a
    // performance hint; action_filter.matches enforces all remaining criteria.
    let ws_actions: Vec<(Option<String>, Action)> = if search_all_workspaces {
        collect_workspace_actions(ctx, open_only)?
    } else {
        collect_all_actions(ctx, &effective_file, open_only)?
            .into_iter()
            .map(|a| (None, a))
            .collect()
    };

    let filtered: Vec<(Option<&str>, &Action)> = ws_actions
        .iter()
        .filter(|(_, a)| action_filter.matches(a))
        .map(|(ws, a)| (ws.as_deref(), a))
        .collect();

    match format {
        Some(crate::argparser::OutputMode::JsonLd) => {
            // Serialize the *filtered* model — --charter/--context/--open-only/--state
            // must narrow JSON-LD output just as they narrow the table and tree.
            let (model, locations, unpublished) =
                filtered_primary_model(ctx, charter_filter, &action_filter)?;
            let jsonld =
                clearhead_cli::serialize_domain_to_jsonld(&model, &locations, &unpublished)
                    .map_err(|e| anyhow::anyhow!("Failed to serialize JSON-LD: {e}"))?;
            println!("{}", jsonld);
        }
        Some(crate::argparser::OutputMode::Json) => {
            // Canonical schema projection — the same shape Core validates against
            // the specifications actions schema. --charter/--context/--open-only/
            // --state narrow it just as they narrow the table and tree.
            let actions: Vec<Action> = filtered.iter().map(|(_, a)| (*a).clone()).collect();
            let document = clearhead_core::schema_export::to_schema_document(&actions);
            println!("{}", serde_json::to_string_pretty(&document)?);
        }
        Some(crate::argparser::OutputMode::Ids) => {
            for (_, action) in &filtered {
                println!("{}", action.id);
            }
        }
        Some(crate::argparser::OutputMode::Table) => print_acts_table(&filtered, multi_ws),
        None => {
            if !std::io::stdout().is_terminal() {
                // Pipe/redirect: emit .actions DSL so output can be saved or piped.
                let actions: Vec<&Action> = filtered.iter().map(|(_, a)| *a).collect();
                let list: clearhead_core::ActionList = actions.into_iter().cloned().collect();
                let text = clearhead_core::format(
                    &list,
                    clearhead_core::OutputFormat::Actions,
                    None,
                    None,
                )
                .map_err(|e| anyhow::anyhow!("Failed to format actions: {}", e))?;
                print!("{}", text);
            } else {
                // TTY: always render the domain hierarchy tree, filtered if needed.
                let (model, _, _) = filtered_primary_model(ctx, charter_filter, &action_filter)?;

                if multi_ws {
                    for (ws_name, ws_path) in ctx.workspace_dirs() {
                        let is_primary = ws_path == ctx.data_dir;
                        let mut ws_model = if is_primary {
                            model.clone()
                        } else {
                            match clearhead_cli::filesystem::load_domain_model(&ws_path) {
                                Ok(m) => m,
                                Err(e) => {
                                    tracing::warn!(
                                        "Skipping workspace '{}': {}",
                                        ws_path.display(),
                                        e
                                    );
                                    continue;
                                }
                            }
                        };
                        clearhead_core::apply_filter(&mut ws_model, &action_filter);
                        println!("▸ {}", ws_name);
                        print!("{}", crate::display::render_domain_tree(&ws_model));
                    }
                } else {
                    print!("{}", crate::display::render_domain_tree(&model));
                }
            }
        }
    }

    Ok(())
}

/// Load the primary domain model, optionally narrowed to a single charter, with
/// the action filter applied. Shared by the JSON-LD and TTY branches so both
/// honor --charter/--context/--open-only/--state identically — the JSON path
/// used to skip this and serialize the whole workspace unfiltered.
fn filtered_primary_model(
    ctx: &CommandContext,
    charter_filter: Option<&str>,
    action_filter: &clearhead_core::ActionFilter,
) -> anyhow::Result<(
    clearhead_core::DomainModel,
    clearhead_core::rdf::app::Locations,
    HashSet<uuid::Uuid>,
)> {
    let workspace = ctx.load_workspace_model()?;
    let unpublished = workspace.unpublished_charter_ids().collect();
    let locations = clearhead_core::rdf::app::Locations::of(&workspace);
    let primary = clearhead_core::DomainModel::from(workspace);
    let mut model = if let Some(query) = charter_filter {
        let charter = super::charter::resolve_charter(&primary.charters, query)?
            .ok_or_else(|| anyhow::anyhow!("No charter found matching '{}'", query))?
            .clone();
        clearhead_core::DomainModel {
            objectives: vec![],
            charters: vec![charter],
        }
    } else {
        primary
    };
    clearhead_core::apply_filter(&mut model, action_filter);
    Ok((model, locations, unpublished))
}

/// Collect actions from the primary workspace and all configured additional workspaces.
/// Each action is paired with its workspace name (`None` when not in multi-workspace context).
/// Same convergence as `collect_all_actions`, fanned out across every configured
/// workspace: the loader gives journal recovery, sidecar hydration, and its own
/// load-finding warnings per workspace, instead of the CLI re-deriving a coarser
/// per-file warn! from a raw parse.
fn collect_workspace_actions(
    ctx: &CommandContext,
    open_only: bool,
) -> anyhow::Result<Vec<(Option<String>, Action)>> {
    let multi_ws = ctx.workspace_dirs().len() > 1;
    let mut result = Vec::new();

    for (ws_name, ws_path) in ctx.workspace_dirs() {
        let is_primary = ws_path == ctx.data_dir;
        let label = if multi_ws { Some(ws_name) } else { None };

        let charters = match clearhead_cli::filesystem::load_workspace(&ws_path) {
            Ok(c) => c,
            Err(e) if is_primary => return Err(e.into()),
            Err(e) => {
                warn!("Skipping workspace '{}': {}", ws_path.display(), e);
                continue;
            }
        };
        let charter_root = clearhead_cli::filesystem::charter_root(&ws_path);

        for mc in &charters {
            let mut open: Vec<Action> = mc
                .actions
                .iter()
                .map(|sourced| sourced.action.clone())
                .collect();
            // Occurrences are not projected into listings — the present due
            // occurrence is a materialized `.actions` line and appears above like
            // any other action; the future is a calendar-view concern.
            if open_only {
                open.retain(is_open_action);
            }
            for action in open {
                result.push((label.clone(), action));
            }
            if !open_only && let Some(actions_file) = &mc.actions_file {
                let completed_path =
                    action_files::completed_actions_path(&charter_root.join(actions_file));
                if let Ok(completed) = action_files::read_actions_in(
                    &ctx.workspace_for_file(&completed_path),
                    &completed_path,
                ) {
                    for action in completed {
                        result.push((label.clone(), action));
                    }
                }
            }
        }
    }

    Ok(result)
}

/// Show details for one action from open and completed action stores.
pub fn show_action(
    ctx: &CommandContext,
    query: &str,
    file: &Option<PathBuf>,
    json: bool,
) -> anyhow::Result<()> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    let actions: Vec<Action> =
        if file.is_none() && !ctx.workspace_config().additional_workspaces.is_empty() {
            collect_workspace_actions(ctx, false)?
                .into_iter()
                .map(|(_, a)| a)
                .collect()
        } else {
            collect_all_actions(ctx, file, false)?
        };

    let action = find_best_match(&actions, query, |_| true)?
        .ok_or_else(|| anyhow::anyhow!("No action found matching '{}'", query))?;
    let sidecars = crate::cli::notes::active_sidecars(ctx)?;
    let notes = clearhead_core::workspace::sidecar::notes_across(&sidecars, action.id);

    if json {
        let document = clearhead_core::schema_export::SchemaDocument {
            actions: vec![
                clearhead_core::schema_export::SchemaAction::from_action(action).with_notes(notes),
            ],
        };
        println!("{}", serde_json::to_string_pretty(&document)?);
        return Ok(());
    }
    println!("{}", crate::display::render_action_detail(action));
    if let Some(section) = crate::cli::notes::notes_section(&notes) {
        print!("\n{section}");
    }
    Ok(())
}

// ============================================================================
// archive actions
// ============================================================================

/// Sweep completed/cancelled actions from `.actions` into `.completed.actions`.
pub fn archive_actions(
    ctx: &CommandContext,
    scope: &Option<String>,
    file: &Option<PathBuf>,
    dry_run: bool,
) -> anyhow::Result<()> {
    let charter_paths: Vec<PathBuf> = if let Some(f) = file {
        vec![f.clone()]
    } else if let Some(s) = scope {
        use crate::cli::resolver::{ResolvedScope, resolve_domain_ref};
        match resolve_domain_ref(ctx, s)? {
            ResolvedScope::Charter { file_path }
            | ResolvedScope::Plan { file_path }
            | ResolvedScope::Action { file_path } => vec![file_path],
        }
    } else {
        clearhead_cli::filesystem::list_action_files(&ctx.data_dir)
            .context("Failed to list workspace")?
    };

    let mut total_archived = 0usize;
    let mut charters_touched = 0usize;

    for actions_path in &charter_paths {
        let archived_count = if dry_run {
            let root = ctx.workspace_for_file(actions_path);
            let active = action_files::read_actions_in(&root, actions_path)?;
            let completed_path = action_files::completed_actions_path(actions_path);
            let completed = action_files::read_actions_in(&root, &completed_path)?;
            clearhead_core::plan_action_archive(&active, &completed, Local::now()).archived_count
        } else {
            let workspace_root = ctx.workspace_for_file(actions_path);
            clearhead_cli::filesystem::archive_actions(&workspace_root, actions_path)?
                .archived_count
        };

        if archived_count == 0 {
            continue;
        }

        if dry_run {
            println!(
                "Would archive {} action(s) from {}",
                archived_count,
                actions_path.display()
            );
        } else {
            info!(
                count = archived_count,
                charter = %actions_path.display(),
                "Actions archived"
            );
        }

        total_archived += archived_count;
        charters_touched += 1;
    }

    if total_archived == 0 {
        println!("Nothing to archive.");
    } else if dry_run {
        println!(
            "Would archive {} action(s) across {} charter(s).",
            total_archived, charters_touched
        );
    } else {
        println!(
            "Archived {} action(s) across {} charter(s).",
            total_archived, charters_touched
        );
    }

    Ok(())
}

// ============================================================================
// Private helpers
// ============================================================================

/// Locate the `.actions` file a mutation verb should operate on. `Ok(None)`
/// means the workspace scan found no match — the caller builds the typed
/// target error; hard errors (io, parse, unknown charter) stay `Err`.
fn find_and_load_open_actions(
    ctx: &CommandContext,
    file: &Option<PathBuf>,
    charter: &Option<String>,
    query: &str,
) -> anyhow::Result<Option<(PathBuf, ActionList)>> {
    find_and_load_actions(ctx, file, charter, query, is_open_action, false)
}

fn find_and_load_actions(
    ctx: &CommandContext,
    file: &Option<PathBuf>,
    charter: &Option<String>,
    query: &str,
    preferred: fn(&Action) -> bool,
    include_completed: bool,
) -> anyhow::Result<Option<(PathBuf, ActionList)>> {
    if let Some(path) = file {
        let actions =
            load_lifecycle_candidates(&ctx.workspace_for_file(path), path, include_completed)?;
        return Ok(Some((path.clone(), actions)));
    }
    if let Some(charter_query) = charter {
        let (mc, ws_root) = resolve_charter_across_workspaces(ctx, charter_query)?;
        let rel = mc.actions_file.as_ref().ok_or_else(|| {
            anyhow::anyhow!("Charter '{}' has no associated actions file", mc.title)
        })?;
        let path = clearhead_cli::filesystem::charter_root(&ws_root).join(rel);
        let actions = load_lifecycle_candidates(&ws_root, &path, include_completed)?;
        return Ok(Some((path, actions)));
    }
    // Search every workspace (respects --workspace); primary errors are hard,
    // additional workspaces are skipped on error like all_domain_models.
    for (_, ws_dir) in ctx.workspace_dirs() {
        match find_act_in_open_files(&ws_dir, query, preferred, include_completed) {
            Ok(Some(found)) => return Ok(Some(found)),
            Ok(None) => {}
            Err(e) if ws_dir == ctx.data_dir => return Err(e),
            Err(_) => {}
        }
    }
    Ok(None)
}

/// Cascades must resolve archived targets too, so Core can distinguish a
/// satisfied no-op from a refusal. Keep the active path as the mutation anchor.
fn load_lifecycle_candidates(
    root: &Path,
    path: &Path,
    include_completed: bool,
) -> anyhow::Result<ActionList> {
    let mut actions = super::load_file_for_mutation(root, path, "action lifecycle")?;
    if include_completed {
        actions.extend(action_files::read_actions_in(
            root,
            &action_files::completed_actions_path(path),
        )?);
    }
    Ok(actions)
}

/// Scan `.actions` files in the workspace for one containing an action matching
/// `query`, preferring the verb's source state before diagnosing a wrong state.
fn find_act_in_open_files(
    data_dir: &Path,
    query: &str,
    preferred: fn(&Action) -> bool,
    include_completed: bool,
) -> anyhow::Result<Option<(PathBuf, ActionList)>> {
    let paths = clearhead_cli::filesystem::list_action_files(data_dir)
        .context("Failed to list workspace")?;
    let mut loaded = Vec::with_capacity(paths.len());
    for path in paths {
        loaded.push((
            path.clone(),
            load_lifecycle_candidates(data_dir, &path, include_completed)?,
        ));
    }

    let candidates: Vec<&Action> = loaded
        .iter()
        .flat_map(|(_, actions)| actions.iter())
        .collect();
    let Some(target_id) =
        find_source_state_match(&candidates, query, preferred)?.map(|action| action.id)
    else {
        return Ok(None);
    };

    Ok(loaded
        .into_iter()
        .find(|(_, actions)| actions.iter().any(|action| action.id == target_id)))
}

/// Build the typed error for a verb whose query matched nothing open
/// (query_output.md, "Errors as data"). A closed match may still sit in an
/// open file (not yet archived) or in a completed archive — either way the
/// action is already closed; with no match anywhere it is not found.
fn verb_target_error(ctx: &CommandContext, query: &str) -> anyhow::Result<VerbError> {
    for (_, ws_dir) in ctx.workspace_dirs() {
        let open_files = clearhead_cli::filesystem::list_action_files(&ws_dir).unwrap_or_default();
        let archives: Vec<PathBuf> = open_files
            .iter()
            .map(|p| action_files::completed_actions_path(p))
            .collect();
        for path in open_files.iter().chain(&archives) {
            let Ok(actions) = action_files::read_actions_in(&ws_dir, path) else {
                continue;
            };
            if let Some(action) = find_best_match(&actions, query, is_closed_action)? {
                return Ok(VerbError::already_closed(action, query));
            }
        }
    }
    Ok(VerbError::NotFound {
        query: query.to_string(),
    })
}

/// Resolve a fuzzy action query to its canonical id for the `query chain`
/// adapter, which binds a canonical IRI to `?TARGET_ACTION` rather than a name.
#[cfg(feature = "sparql")]
pub(crate) fn resolve_action_id(ctx: &CommandContext, query: &str) -> anyhow::Result<uuid::Uuid> {
    let query = super::resolver::reference_argument(ctx, query)?;
    let query: &str = &query;
    let actions = collect_all_actions(ctx, &None, true)?;
    let action = find_best_match(&actions, query, |_| true)?
        .ok_or_else(|| anyhow::anyhow!("No open action found matching '{}'", query))?;
    Ok(action.id)
}

/// Resolve canonical UUID/alias references in core, then apply the CLI-only
/// partial-name search when no reference matches. Ambiguous canonical matches
/// are errors and report candidate identities rather than choosing file order.
fn find_best_match_pos<T>(
    actions: &[T],
    query: &str,
    filter: impl Fn(&Action) -> bool,
) -> anyhow::Result<Option<usize>>
where
    T: std::borrow::Borrow<Action> + clearhead_core::ReferenceEntity,
{
    let query = query.trim_start_matches('/');
    match clearhead_core::select_argument_reference_where(actions, query, |candidate| {
        filter(candidate.borrow())
    })? {
        clearhead_core::ReferenceSelection::Unique { index, .. } => Ok(Some(index)),
        clearhead_core::ReferenceSelection::Ambiguous { indices, .. } => {
            let candidates = indices
                .into_iter()
                .map(|index| canonical_id(actions[index].borrow().id))
                .collect();
            Err(VerbError::Ambiguous {
                query: query.to_string(),
                candidates,
            }
            .into())
        }
        clearhead_core::ReferenceSelection::NotFound if clearhead_core::is_uuid_argument(query) => {
            Ok(None)
        }
        clearhead_core::ReferenceSelection::NotFound => {
            let query_lower = query.to_lowercase();
            Ok(actions.iter().position(|candidate| {
                let action = candidate.borrow();
                filter(action) && action.name.to_lowercase().contains(&query_lower)
            }))
        }
    }
}

/// Prefer eligible targets; retain wrong-state matches only for typed errors.
fn find_source_state_match<'a, T>(
    actions: &'a [T],
    query: &str,
    preferred: fn(&Action) -> bool,
) -> anyhow::Result<Option<&'a Action>>
where
    T: std::borrow::Borrow<Action> + clearhead_core::ReferenceEntity,
{
    match find_best_match(actions, query, preferred)? {
        Some(action) => Ok(Some(action)),
        None => find_best_match(actions, query, |_| true),
    }
}

fn find_best_match<'a, T>(
    actions: &'a [T],
    query: &str,
    filter: impl Fn(&Action) -> bool,
) -> anyhow::Result<Option<&'a Action>>
where
    T: std::borrow::Borrow<Action> + clearhead_core::ReferenceEntity,
{
    Ok(find_best_match_pos(actions, query, filter)?.map(|index| actions[index].borrow()))
}

fn find_action_mut<'a>(
    actions: &'a mut ActionList,
    query: &str,
) -> anyhow::Result<Option<&'a mut Action>> {
    let index = find_best_match_pos(actions, query, is_open_action)?;
    Ok(index.and_then(|index| actions.get_mut(index)))
}

pub(super) fn resolve_markdown_charter<'a>(
    charters: &'a [clearhead_core::MarkdownCharter],
    query: &str,
) -> anyhow::Result<Option<&'a clearhead_core::MarkdownCharter>> {
    let query = super::resolver::charter_reference_argument(
        || {
            charters
                .iter()
                .cloned()
                .map(clearhead_core::Charter::from)
                .collect()
        },
        query,
    )?;
    let query: &str = &query;
    match clearhead_core::select_argument_reference(charters, query)? {
        clearhead_core::ReferenceSelection::Unique { index, .. } => Ok(Some(&charters[index])),
        clearhead_core::ReferenceSelection::Ambiguous { indices, .. } => {
            let candidates = indices
                .into_iter()
                .map(|index| charters[index].id.to_string())
                .collect::<Vec<_>>()
                .join(", ");
            anyhow::bail!(
                "Ambiguous charter reference '{}'; candidates: {}",
                query,
                candidates
            )
        }
        clearhead_core::ReferenceSelection::NotFound if clearhead_core::is_uuid_argument(query) => {
            Ok(None)
        }
        clearhead_core::ReferenceSelection::NotFound => {
            let query_lower = query.to_lowercase();
            Ok(charters
                .iter()
                .find(|charter| charter.title.to_lowercase().contains(&query_lower)))
        }
    }
}

/// Search configured workspaces (respecting `--workspace` filter) for a charter matching `query`.
///
/// Returns the matched charter (owned) and the workspace root it came from.
pub(super) fn resolve_charter_across_workspaces(
    ctx: &CommandContext,
    query: &str,
) -> anyhow::Result<(clearhead_core::MarkdownCharter, PathBuf)> {
    for (_, ws_root) in ctx.workspace_dirs() {
        let is_primary = ws_root == ctx.data_dir;
        let mcs = match clearhead_cli::filesystem::load_workspace(&ws_root) {
            Ok(m) => m,
            Err(e) if is_primary => return Err(e.into()),
            Err(e) => {
                warn!("Skipping workspace '{}': {}", ws_root.display(), e);
                continue;
            }
        };
        if let Some(mc) = resolve_markdown_charter(&mcs, query)? {
            return Ok((mc.clone(), ws_root));
        }
    }
    anyhow::bail!("No charter found matching '{}'", query)
}

/// Print a reminder when the just-added action landed in a `New` Charter: per
/// specifications/charters.md, a `New` Charter's open actions are invisible to
/// engagement until it is explicitly activated, so a silent add would hide
/// work the caller has no reason to suspect is hidden.
fn warn_if_charter_is_new(charter: Option<&clearhead_core::MarkdownCharter>, action_name: &str) {
    let Some(mc) = charter.filter(|mc| mc.state.unwrap_or_default() == CharterState::New) else {
        return;
    };
    let name = mc.alias.as_deref().unwrap_or(&mc.title);
    let id = mc.id;
    eprintln!(
        "note: Charter '{name}' is New; action '{action_name}' is hidden from engagement until \
         it is activated. Run `clearhead update charter urn:uuid:{id} --state active`."
    );
}

/// Match the existing actions anchor, or the anchor a document-only Charter
/// will acquire when the first action is inserted.
fn charter_targets_file(
    charter: &clearhead_core::MarkdownCharter,
    charter_root: &Path,
    target: &Path,
) -> bool {
    charter
        .actions_file
        .clone()
        .or_else(|| {
            charter
                .md_file
                .as_deref()
                .and_then(clearhead_core::workspace::actions_anchor_for_document)
        })
        .is_some_and(|rel| same_actions_file(charter_root, &rel, target))
}

/// True if `actions_file` (relative to the charter root) resolves to the same
/// file as `target` (an absolute or CWD-relative path from the caller).
fn same_actions_file(charter_root: &Path, actions_file: &Path, target: &Path) -> bool {
    let candidate = charter_root.join(actions_file);
    let candidate = std::fs::canonicalize(&candidate).unwrap_or(candidate);
    let absolute_target = if target.is_absolute() {
        target.to_path_buf()
    } else {
        std::env::current_dir().unwrap_or_default().join(target)
    };
    let target = std::fs::canonicalize(&absolute_target).unwrap_or_else(|_| {
        absolute_target
            .parent()
            .and_then(|parent| std::fs::canonicalize(parent).ok())
            .and_then(|parent| absolute_target.file_name().map(|name| parent.join(name)))
            .unwrap_or(absolute_target)
    });
    candidate == target
}

/// Collect actions for the `read` command via the workspace loader — the same
/// journal recovery and sidecar hydration every other command gets; a named
/// `file` that the load quarantined is an error rather than an empty listing.
/// `.completed.actions` files fall outside the loader's domain
/// model by design (they're a closed-action archive, not live workspace state,
/// see `discover_action_files`), so those are still read directly per matching
/// file when `open_only` is false.
fn collect_all_actions(
    ctx: &CommandContext,
    file: &Option<PathBuf>,
    open_only: bool,
) -> anyhow::Result<Vec<Action>> {
    let charter_root = clearhead_cli::filesystem::charter_root(&ctx.data_dir);
    let charters = match file {
        Some(target) => {
            let read = clearhead_cli::filesystem::read_workspace(&ctx.data_dir)?;
            refuse_quarantined_target(&charter_root, &read.findings, target)?;
            read.charters
        }
        None => clearhead_cli::filesystem::load_workspace(&ctx.data_dir)?,
    };

    let matches = |mc: &clearhead_core::MarkdownCharter| match (file, &mc.actions_file) {
        (Some(target), Some(actions_file)) => {
            same_actions_file(&charter_root, actions_file, target)
        }
        (Some(_), None) => false,
        (None, _) => true,
    };

    let matching: Vec<&clearhead_core::MarkdownCharter> =
        charters.iter().filter(|mc| matches(mc)).collect();

    let mut result: Vec<Action> = matching
        .iter()
        .flat_map(|mc| mc.actions.iter().map(|sourced| sourced.action.clone()))
        .collect();

    // Occurrences are not projected into this flat listing — the present due
    // occurrence is a materialized `.actions` line already collected above.

    if open_only {
        result.retain(is_open_action);
    } else {
        for mc in &matching {
            let Some(actions_file) = &mc.actions_file else {
                continue;
            };
            let completed_path =
                action_files::completed_actions_path(&charter_root.join(actions_file));
            result.extend(action_files::read_actions_in(
                &ctx.data_dir,
                &completed_path,
            )?);
        }
    }
    Ok(result)
}

/// Fail when the file the caller named was skipped by the load. Unscoped reads
/// show what they can see; a named target that cannot be read is an error,
/// with the loader's reason and where to look next.
fn refuse_quarantined_target(
    charter_root: &Path,
    findings: &[clearhead_core::workspace::Finding],
    target: &Path,
) -> anyhow::Result<()> {
    let quarantined = findings.iter().find(|finding| {
        finding.severity == clearhead_core::workspace::FindingSeverity::Violation
            && same_actions_file(charter_root, &finding.path, target)
    });
    match quarantined {
        Some(finding) => anyhow::bail!(
            "cannot read {}: {}\nhint: `clearhead lint file {}` lists every issue",
            finding.path.display(),
            finding.message,
            target.display()
        ),
        None => Ok(()),
    }
}

fn is_open_action(action: &Action) -> bool {
    !action.state.is_terminal()
}

fn is_closed_action(action: &Action) -> bool {
    action.state.is_terminal()
}

fn print_acts_table(ws_actions: &[(Option<&str>, &Action)], multi_ws: bool) {
    use comfy_table::{Cell, Table};

    let mut table = Table::new();
    let mut headers: Vec<&str> = vec!["id", "state", "name", "scheduled_at", "duration"];
    if multi_ws {
        headers.insert(0, "workspace");
    }
    table.set_header(headers);

    let ids: Vec<_> = ws_actions.iter().map(|(_, action)| action.id).collect();
    let short_ids = crate::display::unique_short_ids(&ids);

    for (ws, action) in ws_actions {
        let short_id = &short_ids[&action.id];
        let state = format!("{:?}", action.state);
        let scheduled = action
            .planned
            .map(|p| p.start.at().format("%Y-%m-%d %H:%M").to_string())
            .unwrap_or_else(|| "—".to_string());
        let duration = action
            .planned
            .and_then(|p| p.duration())
            .map(|d| format!("{}m", d.num_minutes()))
            .unwrap_or_else(|| "—".to_string());

        let mut row = vec![
            Cell::new(short_id),
            Cell::new(state),
            Cell::new(&action.name),
            Cell::new(scheduled),
            Cell::new(duration),
        ];
        if multi_ws {
            row.insert(0, Cell::new(ws.unwrap_or("—")));
        }
        table.add_row(row);
    }

    println!("{}", table);
}

#[cfg(test)]
mod resolution_tests {
    use super::*;
    use uuid::Uuid;

    fn make_action(name: &str, alias: Option<&str>) -> Action {
        Action {
            id: Uuid::now_v7(),
            name: name.to_string(),
            alias: alias.map(|s| s.to_string()),
            ..Default::default()
        }
    }

    #[test]
    fn alias_beats_earlier_name_contains_match() {
        // An earlier name-contains match must not shadow a later exact alias —
        // the bug that let `complete`/`update`/`cancel`/`delete` act on the
        // wrong action when a query happened to substring-match an earlier name.
        let actions = vec![
            make_action("Fix staging server", None),
            make_action("Deploy", Some("staging")),
        ];

        let found = find_best_match(&actions, "staging", |_| true)
            .unwrap()
            .unwrap();
        assert_eq!(found.name, "Deploy");
        assert_eq!(found.alias.as_deref(), Some("staging"));
    }

    #[test]
    fn sigil_selects_the_uuid_and_bare_selects_the_alias() {
        let mut target = make_action("Target action", None);
        target.id = Uuid::parse_str("aaaaaaaa-0000-7000-8000-000000000000").unwrap();
        let short = &target.id.to_string()[..8];
        let actions = vec![
            make_action("Alias holder", Some(short.to_owned()).as_deref()),
            target.clone(),
        ];

        let found = find_best_match(&actions, &format!("#{short}"), |_| true)
            .unwrap()
            .unwrap();
        assert_eq!(found.id, target.id);
        let found = find_best_match(&actions, short, |_| true).unwrap().unwrap();
        assert_eq!(found.name, "Alias holder");
    }

    #[test]
    fn full_uuid_reference_beats_name_search() {
        let target = make_action("Target action", None);
        let decoy = make_action(&format!("#{}", target.id), None);
        let actions = vec![decoy, target.clone()];

        let found = find_best_match(&actions, &format!("#{}", target.id), |_| true)
            .unwrap()
            .unwrap();
        assert_eq!(found.id, target.id);
        // Bare, the UUID is alias syntax: it errors with the `#` hint rather
        // than name-searching.
        let error = find_best_match(&actions, &target.id.to_string(), |_| true).unwrap_err();
        assert!(error.to_string().contains(&format!("'#{}'", target.id)));
    }

    #[test]
    fn urn_uuid_form_resolves_by_identity() {
        // The query contract exports `id` as `urn:uuid:…` — the verb must
        // accept canonical identity exactly as exported, unpeeled.
        let target = make_action("Target action", None);
        let actions = vec![make_action("Decoy", None), target.clone()];

        let query = format!("urn:uuid:{}", target.id);
        let found = find_best_match(&actions, &query, |_| true)
            .unwrap()
            .unwrap();
        assert_eq!(found.id, target.id);
    }

    #[test]
    fn uuid_query_never_degrades_to_fuzzy_match() {
        // A UUID-shaped query that matches no id must fail, not fall through
        // to name-contains — an automated loop acting on a stale id must get
        // not-found, never a write to an unrelated action.
        let ghost = Uuid::now_v7();
        let decoy = make_action(&format!("Notes about #{ghost} and URN:UUID:{ghost}"), None);
        let actions = vec![decoy];

        assert!(
            find_best_match(&actions, &ghost.to_string(), |_| true)
                .unwrap()
                .is_none()
        );
        for query in [
            format!("urn:uuid:{ghost}"),
            format!("URN:UUID:{ghost}"),
            format!("Urn:Uuid:{ghost}"),
            format!("#{ghost}"),
        ] {
            assert!(
                find_best_match(&actions, &query, |_| true)
                    .unwrap()
                    .is_none()
            );
        }
    }

    #[test]
    fn ambiguous_short_uuid_is_an_error() {
        let mut first = make_action("First", None);
        first.id = Uuid::parse_str("dead0000-0000-7000-8000-000000000001").unwrap();
        let mut second = make_action("Second", None);
        second.id = Uuid::parse_str("deadffff-0000-7000-8000-000000000002").unwrap();

        let error = find_best_match(&[first, second], "#dead", |_| true).unwrap_err();
        assert!(error.to_string().contains("Ambiguous action reference"));
    }
}
