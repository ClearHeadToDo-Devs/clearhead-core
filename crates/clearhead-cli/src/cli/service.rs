use std::io::IsTerminal;

use anyhow::Context;
use tracing::{debug, info, warn};

use crate::cli::{CommandContext, load_file_for_read};
use clearhead_cli::telemetry::{TelemetryEvent, TelemetryRecord, Tool, emit};
use clearhead_core::{Reconcile, SyncEntry};

/// Compatibility shim for the standalone `clearhead-lsp` process.
///
/// stdin/stdout/stderr are inherited so the child speaks LSP directly to the
/// editor. On Unix `exec` replaces the CLI process entirely; other platforms
/// wait for the external server and return its exit status.
pub fn start_lsp() -> anyhow::Result<()> {
    let executable = std::env::var_os("CLEARHEAD_LSP").unwrap_or_else(|| "clearhead-lsp".into());
    info!(server = ?executable, "Delegating to standalone Language Server");

    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        let error = std::process::Command::new(&executable).exec();
        Err(error).with_context(|| format!("Failed to exec {:?}", executable))
    }

    #[cfg(not(unix))]
    {
        let status = std::process::Command::new(&executable)
            .status()
            .with_context(|| format!("Failed to start {:?}", executable))?;
        if !status.success() {
            anyhow::bail!("clearhead-lsp exited with {status}");
        }
        Ok(())
    }
}

pub fn sync_events(
    ctx: &CommandContext,
    file: &Option<std::path::PathBuf>,
    dry_run: bool,
) -> anyhow::Result<()> {
    let input_file = ctx.resolve_action_file(file.as_ref());
    debug!(input_file = %input_file.display(), dry_run = dry_run, "Executing Sync Events");

    let actions = load_file_for_read(
        &ctx.workspace_for_file(&input_file),
        &input_file,
        "sync events",
    )?;
    let mut sync_count = 0;
    let skip_count = 0; // TODO: track which events already exist

    for action in &actions {
        let uuid_str = action.id.to_string();

        if dry_run {
            println!("Would sync: {} #{}", action.name, uuid_str);
        } else {
            let timestamp = action
                .created_at
                .map(|created| created.at().with_timezone(&chrono::Utc))
                .unwrap_or_else(chrono::Utc::now);

            let record = TelemetryRecord::with_timestamp(
                timestamp,
                Tool::Cli,
                Some(uuid_str.clone()),
                TelemetryEvent::ActionCreated {
                    name: action.name.clone(),
                    file_path: input_file.display().to_string(),
                },
            );

            if let Err(e) = emit(record) {
                warn!(error = %e, "Failed to emit backfill event");
            }

            debug!(action_uuid = %uuid_str, "Backfilled event for action");
        }
        sync_count += 1;
    }

    if dry_run {
        info!(sync_count, skip_count, "SyncEvents dry run complete");
        println!(
            "Dry run complete. {} actions to sync, {} already present.",
            sync_count, skip_count
        );
    } else {
        info!(sync_count, skip_count, "SyncEvents complete");
        println!(
            "Sync complete. {} events backfilled, {} already present.",
            sync_count, skip_count
        );
    }
    Ok(())
}

pub fn sync_calendar(
    ctx: &CommandContext,
    dry_run: bool,
    conflict: Option<crate::argparser::ConflictResolutionArg>,
    action: Option<String>,
    options: clearhead_cli::filesystem::CalendarSyncOptions,
) -> anyhow::Result<()> {
    ctx.require_source_integrity("sync calendar")?;
    let action = action
        .map(|query| conflict_reference(ctx, &query))
        .transpose()?;
    let choice = conflict_choice(conflict, action);
    let mut options = options;
    let mut prompted = false;

    // In a terminal, ask for each proposal no flag answered (Decision 56,
    // amended 2026-12-14), then for each conflict no flag settled
    // (=conflict-choices); otherwise both are deferred and listed.
    if !dry_run && std::io::stdin().is_terminal() && std::io::stdout().is_terminal() {
        let preview = clearhead_cli::filesystem::preview_calendar_sync_with_options(
            &ctx.data_dir,
            choice.as_ref(),
            ctx.config.plan_component,
            options.clone(),
        )?;
        super::kind_prompt::ask(
            &mut std::io::stdin().lock(),
            &mut std::io::stdout(),
            &preview.report.kind_changes,
            &mut options.answers,
        )?;
        super::conflict_prompt::ask(
            &mut std::io::stdin().lock(),
            &mut std::io::stdout(),
            &preview.report.conflict_decisions(),
            &mut options.conflicts,
        )?;
        prompted = true;
    }

    if dry_run {
        let preview = clearhead_cli::filesystem::preview_calendar_sync_with_options(
            &ctx.data_dir,
            choice.as_ref(),
            ctx.config.plan_component,
            options,
        )?;
        render_sync_report(&preview.report, false);
        let tally = preview.report.tally();
        info!(?tally, "Calendar sync dry run complete");
        println!(
            "Dry run complete. {} push, {} pull, {} converged, {} conflict.",
            tally.take_action, tally.take_calendar, tally.converged, tally.conflict
        );
        exit_if_unresolved(
            tally.conflict,
            preview.report.kind_changes.len(),
            preview.report.held.len(),
        );
        return Ok(());
    }

    let result = clearhead_cli::filesystem::sync_calendar_with_options(
        &ctx.data_dir,
        choice.as_ref(),
        ctx.config.plan_component,
        options,
    )?;

    // Name the collections this sync materialized. A collection directory is a
    // stable path key, so the readable name lives in the vdir metadata file
    // that calendar clients and `vdirsyncer metasync` read. Done before the
    // "already in sync" early return, which is exactly the case where the vdir
    // exists but has never been named.
    let named = ctx.refresh_collection_displaynames();
    if named > 0 {
        debug!(
            collections = named,
            "Refreshed vdir collection display names"
        );
    }

    render_sync_report(&result.report, prompted);
    emit_conversions(&result.report);
    let deferred = result.report.kind_changes.len();
    let held = result.report.held.len();

    if result.report.is_empty() {
        println!("Already in sync.");
        return Ok(());
    }

    let applied = result.applied;
    info!(?applied, "Calendar sync complete");
    println!(
        "Sync complete. {} push, {} pull, {} converged, {} conflict.",
        applied.take_action, applied.take_calendar, applied.converged, applied.conflict
    );
    exit_if_unresolved(applied.conflict, deferred, held);
    Ok(())
}

/// Record each accepted kind change (`observability.md`): the Habit keeps the
/// converted Action's native UUID.
fn emit_conversions(report: &clearhead_core::SyncReport) {
    for (id, _) in &report.kind_converted {
        let event = TelemetryEvent::ConvertedToHabit {
            habit_uuid: id.to_string(),
            converted_from: id.to_string(),
        };
        if let Err(error) =
            clearhead_cli::telemetry::emit_event(Tool::Cli, Some(id.to_string()), event)
        {
            warn!(%error, "Failed to emit converted_to_habit");
        }
    }
}

/// Exit status for a sync that finished but left conflicts for a person to
/// decide, distinct from `1` for a sync that could not run.
const UNRESOLVED_CONFLICTS: i32 = 2;

/// Fail a sync that left conflicts, kind changes or held calendar files for a
/// person to settle, so automation notices them.
fn exit_if_unresolved(conflicts: usize, kind_changes: usize, held: usize) {
    if conflicts > 0 {
        eprintln!(
            "{conflicts} conflict(s) left unresolved; choose a side with `clearhead sync calendar --conflict action|calendar [--action <alias or id>]`"
        );
    }
    if kind_changes > 0 {
        eprintln!(
            "{kind_changes} kind change(s) proposed and deferred: nothing changed for them, and the next sync asks again; answer with `clearhead sync calendar --accept '#<id>'`, `--revert '#<id>'` or `--accept-all`"
        );
    }
    if held > 0 {
        eprintln!(
            "{held} calendar file(s) held: they are left as they are, and no event is read as deleted until each reads cleanly or is removed"
        );
    }
    if conflicts > 0 || kind_changes > 0 || held > 0 {
        std::process::exit(UNRESOLVED_CONFLICTS);
    }
}

/// `prompted`: the terminal prompt has already shown each kind change.
fn render_sync_report(report: &clearhead_core::SyncReport, prompted: bool) {
    for warning in &report.warnings {
        eprintln!("{}", warning);
    }
    for (path, reason) in &report.held {
        eprintln!("held {path}: {reason}");
    }
    for import in &report.imports {
        println!(
            "pull calendar → new action: {} #{} ({})",
            import.action.title, import.action.id, import.charter_name
        );
    }
    for entry in &report.entries {
        println!("{}", render_sync_entry(entry));
    }
    for (id, name) in &report.habit_adoptions {
        println!("pull calendar → new habit: {name} #{id}");
    }
    for id in &report.habit_exports {
        println!("push habit → calendar series created: #{id}");
    }
    for id in &report.habit_pending {
        println!("pull calendar → habit retained occurrence overrides: #{id}");
    }
    for entry in &report.habit_series {
        let target = if entry.action_id.is_some() {
            "action"
        } else {
            "habit"
        };
        let mut changes = Vec::new();
        render_merge_field(target, "title", &entry.title, &mut changes);
        render_merge_field(target, "recurrence", &entry.recurrence, &mut changes);
        render_merge_field(target, "description", &entry.description, &mut changes);
        render_merge_field(target, "block", &entry.block, &mut changes);
        render_merge_field(target, "exceptions", &entry.exceptions, &mut changes);
        println!(
            "{}: {} #{}",
            changes.join(", "),
            entry.name,
            entry.target_id()
        );
    }
    for change in &report.kind_changes {
        print!("{}", super::kind_prompt::render_deferred(change, prompted));
    }
    for (id, name) in &report.kind_converted {
        println!("pull calendar → kind change accepted, now a Habit: {name} #{id}");
    }
    for (id, name) in &report.kind_reverted {
        println!("push action → calendar kind change reverted, one-off again: {name} #{id}");
    }
    for (id, name, action) in &report.kind_ended {
        println!(
            "pull calendar → kind change accepted, Habit ended: {name} #{id}; one-off Action #{action}"
        );
    }
    for (id, name) in &report.habit_closures {
        println!("pull calendar → series deleted, Habit completed: {name} #{id}");
    }
    for (id, name) in &report.kind_restored {
        println!("push habit → calendar kind change reverted, recurring again: {name} #{id}");
    }
    for lifecycle in &report.lifecycle {
        match lifecycle.kind {
            clearhead_core::SyncLifecycleKind::CalendarDeleted => println!(
                "pull calendar → action unscheduled: #{}",
                lifecycle.action_id
            ),
            clearhead_core::SyncLifecycleKind::ActionUnscheduled => println!(
                "push action → calendar Plan removed: #{}",
                lifecycle.action_id
            ),
        }
    }
}

/// `--action` names an Action or Habit by any reference. A sync's conflicts
/// carry ids only, so an alias or alias path becomes its `urn:uuid:` form here;
/// an id reference, and an alias that names nothing or more than one item, is
/// passed on as written for the conflicts to match or refuse.
fn conflict_reference(ctx: &CommandContext, query: &str) -> anyhow::Result<String> {
    let query = super::resolver::reference_argument(ctx, query)?.into_owned();
    if query.starts_with('#') || query.starts_with("urn:uuid:") {
        return Ok(query);
    }
    let read = clearhead_cli::filesystem::read_workspace(&ctx.data_dir)?;
    let matches: Vec<_> = read
        .charters
        .iter()
        .flat_map(|charter| {
            let habits = charter
                .habits
                .iter()
                .flat_map(|habit| std::iter::once(&habit.definition).chain(&habit.children));
            charter
                .actions
                .iter()
                .map(|sourced| &sourced.action)
                .chain(habits)
        })
        .filter(|action| action.alias.as_deref() == Some(query.as_str()))
        .map(|action| action.id)
        .collect();
    Ok(match matches.as_slice() {
        [id] => format!("urn:uuid:{id}"),
        _ => query,
    })
}

fn conflict_choice(
    side: Option<crate::argparser::ConflictResolutionArg>,
    action: Option<String>,
) -> Option<clearhead_core::SyncConflictChoice> {
    let prefer = match side? {
        crate::argparser::ConflictResolutionArg::Action => {
            clearhead_core::SyncConflictResolution::PreferAction
        }
        crate::argparser::ConflictResolutionArg::Calendar => {
            clearhead_core::SyncConflictResolution::PreferCalendar
        }
    };
    Some(clearhead_core::SyncConflictChoice { prefer, action })
}

fn render_sync_entry(entry: &SyncEntry) -> String {
    let mut changes = Vec::new();
    render_field("scheduled_at", &entry.scheduled_at, &mut changes);
    render_field("scheduled_end", &entry.scheduled_end, &mut changes);
    render_field("state", &entry.state, &mut changes);
    render_field("title", &entry.title, &mut changes);
    render_field("description", &entry.description, &mut changes);
    render_field("priority", &entry.priority, &mut changes);
    render_field("contexts", &entry.contexts, &mut changes);
    format!(
        "{}: {} #{}",
        changes.join(", "),
        entry.name,
        entry.action_id
    )
}

fn render_field<T: std::fmt::Debug>(name: &str, outcome: &Reconcile<T>, output: &mut Vec<String>) {
    render_merge_field("action", name, outcome, output);
}

fn render_merge_field<T: std::fmt::Debug>(
    native: &str,
    name: &str,
    outcome: &Reconcile<T>,
    output: &mut Vec<String>,
) {
    let text = match outcome {
        Reconcile::NoOp => return,
        Reconcile::TakeAction(_) => format!("push {native} → calendar {name}"),
        Reconcile::TakeCalendar(_) => format!("pull calendar → {native} {name}"),
        Reconcile::Converged(_) => format!("converged {name}"),
        Reconcile::Conflict { action, calendar } => {
            format!("conflict {name} {native}={action:?} calendar={calendar:?}")
        }
    };
    output.push(text);
}
