use anyhow::Context;
use std::collections::HashSet;
use std::path::{Path, PathBuf};

use tracing::info;

use crate::argparser;
use crate::cli::CommandContext;
use clearhead_core::workspace::CharterIdSource;
use clearhead_core::{ActionState, Charter, CharterState};

use super::action::resolve_charter_across_workspaces;
use super::verb_result::{VerbOutcome, canonical_id, emit};

/// Resolve the `.md` path for a charter, and whether it must be created.
///
/// An existing `md_file` is used verbatim. Otherwise the path is derived so it
/// re-infers to the *same* charter as its `.actions` file — mirroring the
/// loader's pairing rule (`store::pathing`). A named charter pairs by stem
/// (`foo.actions` ↔ `foo.md`); a primary `next.actions` charter, including the
/// workspace root, pairs with the `README.md` in its directory. Choosing the wrong
/// name materializes a phantom, colliding charter — the bug this guards against.
fn charter_md_path(
    mc: &clearhead_core::MarkdownCharter,
    charter_root: &Path,
    title: &str,
) -> (PathBuf, bool) {
    if let Some(md_rel) = &mc.md_file {
        return (charter_root.join(md_rel), false);
    }
    let path = mc
        .actions_file
        .as_ref()
        .and_then(|p| clearhead_core::workspace::document_anchor_for_actions(p))
        .map(|p| charter_root.join(p))
        .unwrap_or_else(|| {
            let slug = title.to_lowercase().replace(' ', "-").replace('&', "and");
            charter_root.join(format!("{}.md", slug))
        });
    (path, true)
}

/// Return the directory within `ws_root`'s charter tree where children of `parent` should live.
///
/// - Root charter (`next.actions`): children go flat in charter_root
/// - Named flat charter (`lsp.actions`): children go in `charter_root/lsp/`
/// - Nested charter (`lsp/diag.actions`): children go in `charter_root/lsp/diag/`
fn sub_charter_dir(
    ws_root: &Path,
    parent: &clearhead_core::MarkdownCharter,
) -> anyhow::Result<PathBuf> {
    let charter_root = clearhead_cli::filesystem::charter_root(ws_root);
    let acts_rel = parent.actions_file.as_ref().ok_or_else(|| {
        anyhow::anyhow!(
            "Parent charter '{}' has no associated actions file; cannot determine placement",
            parent.title
        )
    })?;
    let without_ext = acts_rel
        .to_str()
        .and_then(|s| s.strip_suffix(".actions"))
        .unwrap_or("");
    if without_ext == clearhead_core::workspace::ROOT_ANCHOR_STEM {
        Ok(charter_root)
    } else {
        Ok(charter_root.join(without_ext))
    }
}

/// Find a MarkdownCharter by matching a file path against known charter files.
/// `file` may be absolute; it is made relative to `charter_root` before comparison.
fn resolve_charter_by_file<'a>(
    mcs: &'a [clearhead_core::MarkdownCharter],
    file: &std::path::Path,
    charter_root: &std::path::Path,
) -> Option<&'a clearhead_core::MarkdownCharter> {
    let abs_file = std::fs::canonicalize(file)
        .unwrap_or_else(|_| std::env::current_dir().unwrap_or_default().join(file));
    let abs_root =
        std::fs::canonicalize(charter_root).unwrap_or_else(|_| charter_root.to_path_buf());
    let rel = abs_file.strip_prefix(&abs_root).unwrap_or(&abs_file);
    mcs.iter().find(|mc| {
        mc.actions_file.as_deref() == Some(rel)
            || mc.habits_file.as_deref() == Some(rel)
            || mc.md_file.as_deref() == Some(rel)
    })
}

/// Resolve a MarkdownCharter from either a query string or a file path.
fn find_target_charter<'a>(
    mcs: &'a [clearhead_core::MarkdownCharter],
    query: Option<&str>,
    file: Option<&std::path::Path>,
    charter_root: &std::path::Path,
) -> anyhow::Result<&'a clearhead_core::MarkdownCharter> {
    if let Some(file_path) = file {
        return resolve_charter_by_file(mcs, file_path, charter_root)
            .ok_or_else(|| anyhow::anyhow!("No charter found for file: {}", file_path.display()));
    }
    if let Some(q) = query {
        let charters: Vec<Charter> = mcs.iter().cloned().map(Charter::from).collect();
        let mc = resolve_charter(&charters, q)?
            .ok_or_else(|| anyhow::anyhow!("No charter found matching '{}'", q))?;
        return mcs
            .iter()
            .find(|c| c.id == mc.id)
            .ok_or_else(|| anyhow::anyhow!("Internal: MarkdownCharter for '{}' missing", q));
    }
    anyhow::bail!("Provide a charter name/alias/UUID or --file <path>")
}

pub fn read_charters(
    ctx: &CommandContext,
    format: &Option<argparser::OutputMode>,
    explicit_only: bool,
) -> anyhow::Result<()> {
    let multi_ws = ctx.workspace_dirs().len() > 1;
    let keep = |alias: &Option<String>, description: &Option<String>| {
        !explicit_only || alias.is_some() || description.is_some()
    };
    // Load once: identity provenance lives on the source charters, and a
    // second load would mint different ephemeral ids.
    let workspaces = load_source_charters(ctx)?;

    if matches!(format, Some(argparser::OutputMode::Json)) {
        return print_charters_json(&workspaces, keep);
    }

    // Charters without a document-declared id must not publish their id.
    type Projected = (
        String,
        clearhead_core::DomainModel,
        clearhead_core::rdf::app::Locations,
        HashSet<uuid::Uuid>,
    );
    let models: Vec<Projected> = workspaces
        .into_iter()
        .map(|(name, root, charters)| {
            let anonymous = charters
                .iter()
                .filter(|charter| charter.id_source != CharterIdSource::Document)
                .map(|charter| charter.id)
                .collect();
            let workspace = clearhead_cli::filesystem::load_workspace_envelope(&root, charters);
            let locations = clearhead_core::rdf::app::Locations::of(&workspace);
            let mut model: clearhead_core::DomainModel = workspace.into();
            model
                .charters
                .retain(|charter| keep(&charter.alias, &charter.description));
            (name, model, locations, anonymous)
        })
        .filter(|(_, model, _, _)| !model.charters.is_empty())
        .collect();

    if models.is_empty() {
        println!("No charters found.");
        return Ok(());
    }

    match format {
        Some(argparser::OutputMode::Json) => unreachable!("JSON is printed from source charters"),
        Some(argparser::OutputMode::JsonLd) => {
            for (_, model, locations, without_declared_id) in &models {
                let jsonld = clearhead_cli::serialize_domain_to_jsonld(
                    model,
                    locations,
                    without_declared_id,
                )
                .map_err(|e| anyhow::anyhow!("Failed to serialize JSON-LD: {e}"))?;
                println!("{}", jsonld);
            }
        }
        Some(argparser::OutputMode::Ids) => {
            for (_, model, _, without_declared_id) in &models {
                for charter in &model.charters {
                    if !without_declared_id.contains(&charter.id) {
                        println!("{}", charter.id);
                    }
                }
            }
        }
        Some(argparser::OutputMode::Table) => {
            let workspaces: Vec<(String, Vec<Charter>)> = models
                .into_iter()
                .map(|(n, m, _, _)| (n, m.charters))
                .collect();
            print_charter_table(&workspaces, multi_ws);
        }
        None => {
            // The charter tree with open action counts, wherever stdout goes.
            for (ws_name, model, _, _) in &models {
                if multi_ws {
                    println!("▸ {}", ws_name);
                }
                print!("{}", crate::display::render_charter_tree(model));
            }
        }
    }
    Ok(())
}

/// Canonical charters.schema.json output, projected from source charters so
/// document sections, log and defaults survive (the domain Charter drops them).
fn print_charters_json(
    workspaces: &[(String, PathBuf, Vec<clearhead_core::MarkdownCharter>)],
    keep: impl Fn(&Option<String>, &Option<String>) -> bool,
) -> anyhow::Result<()> {
    let mut rows = Vec::new();
    for (_, root, charters) in workspaces {
        for charter in charters
            .iter()
            .filter(|charter| keep(&charter.alias, &charter.description))
        {
            rows.push(charter_row(root, charter)?);
        }
    }
    println!(
        "{}",
        serde_json::to_string_pretty(&clearhead_core::workspace::project_charters_schema(rows))?
    );
    Ok(())
}

/// One charter's charters.schema.json row, from its source document so
/// sections and the legacy log survive.
fn charter_row(
    root: &std::path::Path,
    charter: &clearhead_core::MarkdownCharter,
) -> anyhow::Result<serde_json::Value> {
    let content = charter
        .md_file
        .as_ref()
        .map(|path| {
            let path = clearhead_cli::filesystem::charter_root(root).join(path);
            std::fs::read_to_string(&path)
                .with_context(|| format!("Cannot read charter document {}", path.display()))
        })
        .transpose()?;
    clearhead_core::workspace::project_charter_schema(charter, content.as_deref())
        .map_err(|error| anyhow::anyhow!("Cannot project charter {}: {error}", charter.title))
}

fn load_source_charters(
    ctx: &CommandContext,
) -> anyhow::Result<Vec<(String, PathBuf, Vec<clearhead_core::MarkdownCharter>)>> {
    let mut workspaces = Vec::new();
    for (name, root) in ctx.workspace_dirs() {
        let is_primary = root == ctx.data_dir;
        match clearhead_cli::filesystem::load_workspace(&root) {
            Ok(charters) => workspaces.push((name, root, charters)),
            Err(error) if is_primary => return Err(error.into()),
            Err(error) => tracing::warn!(workspace = %root.display(), %error, "Skipping workspace"),
        }
    }
    Ok(workspaces)
}

fn print_charter_table(workspaces: &[(String, Vec<Charter>)], multi_ws: bool) {
    use comfy_table::{Cell, Color, Table, presets::UTF8_FULL};

    let mut table = Table::new();
    let mut headers = vec![
        Cell::new("Title").fg(Color::Cyan),
        Cell::new("Alias").fg(Color::Cyan),
        Cell::new("Parent").fg(Color::Cyan),
        Cell::new("Open Actions").fg(Color::Cyan),
    ];
    if multi_ws {
        headers.insert(0, Cell::new("Workspace").fg(Color::Cyan));
    }
    table.load_preset(UTF8_FULL).set_header(headers);

    for (ws_name, charters) in workspaces {
        let sorted = sort_charters_hierarchically(charters);
        for charter in sorted {
            let open = open_act_count(charter);
            let mut row = vec![
                Cell::new(&charter.title),
                Cell::new(charter.alias.as_deref().unwrap_or("-")),
                Cell::new(charter.parent.as_deref().unwrap_or("-")),
                Cell::new(if open > 0 {
                    open.to_string()
                } else {
                    "-".to_string()
                }),
            ];
            if multi_ws {
                row.insert(0, Cell::new(ws_name));
            }
            table.add_row(row);
        }
    }

    println!("{table}");
}

/// Flatten charters into depth-first hierarchy order for tabular display.
///
/// Roots (charters that are not a child of any other in the set) come first,
/// each followed by its descendants. Parent resolution follows
/// [`Charter::parent_in`] — one unambiguous alias or UUID, never title.
fn sort_charters_hierarchically(charters: &[Charter]) -> Vec<&Charter> {
    let mut roots: Vec<&Charter> = charters
        .iter()
        .filter(|c| c.parent_in(charters).is_none())
        .collect();
    roots.sort_by(|a, b| a.title.cmp(&b.title));

    let mut result = Vec::new();
    for root in roots {
        flatten_charter_hierarchy(root, charters, &mut result);
    }
    result
}

fn flatten_charter_hierarchy<'a>(
    charter: &'a Charter,
    all: &'a [Charter],
    result: &mut Vec<&'a Charter>,
) {
    result.push(charter);
    let mut kids: Vec<&Charter> = all
        .iter()
        .filter(|c| c.parent_in(all).is_some_and(|p| p.id == charter.id))
        .collect();
    kids.sort_by(|a, b| a.title.cmp(&b.title));
    for kid in kids {
        flatten_charter_hierarchy(kid, all, result);
    }
}

fn open_act_count(charter: &Charter) -> usize {
    charter
        .actions
        .iter()
        .filter(|a| !matches!(a.state, ActionState::Completed | ActionState::Cancelled))
        .count()
}

pub fn show_charter(ctx: &CommandContext, query: &str, json: bool) -> anyhow::Result<()> {
    let workspaces = load_source_charters(ctx)?;
    let sources: Vec<(&PathBuf, &clearhead_core::MarkdownCharter)> = workspaces
        .iter()
        .flat_map(|(_, root, charters)| charters.iter().map(move |charter| (root, charter)))
        .collect();
    let charters: Vec<Charter> = sources
        .iter()
        .map(|(_, charter)| Charter::from((*charter).clone()))
        .collect();

    let candidates: Vec<&Charter> = charters.iter().collect();
    let found = resolve_charter(&candidates, query)?
        .ok_or_else(|| anyhow::anyhow!("No charter found matching '{}'", query))?;
    let (root, source) = sources
        .iter()
        .find(|(_, charter)| charter.id == found.id)
        .expect("a resolved charter comes from the sources");
    let declared = source.id_source == CharterIdSource::Document;
    let sidecars = crate::cli::notes::active_sidecars(ctx)?;
    let notes = clearhead_core::workspace::sidecar::notes_across(&sidecars, found.id);

    if json {
        let row = clearhead_core::workspace::with_charter_notes(charter_row(root, source)?, notes);
        println!(
            "{}",
            serde_json::to_string_pretty(&clearhead_core::workspace::project_charters_schema(
                vec![row]
            ))?
        );
        return Ok(());
    }
    println!("{}", crate::display::render_charter_detail(found, declared));
    if let Some(section) = crate::cli::notes::notes_section(&notes) {
        print!("\n{section}");
    }
    // The legacy `## Log` stays readable here until it is migrated to notes.
    let row = charter_row(root, source)?;
    if let Some(entries) = row.get("log").and_then(|log| log.as_array()) {
        println!("\nlog:");
        for entry in entries {
            let text = entry["text"].as_str().unwrap_or_default();
            match entry["at"].as_str() {
                Some(at) => println!("  {at}  {text}"),
                None => println!("  {text}"),
            }
        }
    }
    Ok(())
}

/// Resolve a charter by canonical UUID/alias reference, with partial-title
/// matching retained as an explicit human-friendly command search fallback.
pub fn resolve_charter<'a, T>(charters: &'a [T], query: &str) -> anyhow::Result<Option<&'a Charter>>
where
    T: std::borrow::Borrow<Charter> + clearhead_core::ReferenceEntity,
{
    let query = super::resolver::charter_reference_argument(
        || {
            charters
                .iter()
                .map(|charter| charter.borrow().clone())
                .collect()
        },
        query.trim_start_matches('/'),
    )?;
    let query: &str = &query;
    match clearhead_core::select_argument_reference(charters, query)? {
        clearhead_core::ReferenceSelection::Unique { index, .. } => {
            Ok(Some(charters[index].borrow()))
        }
        clearhead_core::ReferenceSelection::Ambiguous { indices, .. } => {
            let candidates = indices
                .into_iter()
                .map(|index| charters[index].borrow().id.to_string())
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
            Ok(charters.iter().find_map(|candidate| {
                let charter = candidate.borrow();
                charter
                    .title
                    .to_lowercase()
                    .contains(&query_lower)
                    .then_some(charter)
            }))
        }
    }
}

/// The shared scaffold for newly declared charters, including implicit ones.
pub(super) fn new_charter(
    id: uuid::Uuid,
    title: &str,
    alias: Option<String>,
    parent: Option<String>,
) -> Charter {
    Charter {
        base: None,
        predecessors: vec![],
        id,
        title: title.to_string(),
        description: None,
        alias,
        parent,
        objectives: None,
        state: Some(CharterState::New),
        habits: vec![],
        plans: vec![],
        actions: vec![],
    }
}

pub fn add_charter(
    ctx: &CommandContext,
    title: &str,
    alias: &Option<String>,
    parent: &Option<String>,
    template: &Option<String>,
    dry_run: bool,
) -> anyhow::Result<()> {
    use clearhead_core::workspace::templates;

    let id = uuid::Uuid::now_v7();
    let charter = new_charter(id, title, alias.clone(), parent.clone());

    let filename = alias
        .as_deref()
        .unwrap_or(title)
        .to_lowercase()
        .replace(' ', "-")
        .replace('&', "and");

    // If a parent is specified, resolve it to find the correct workspace and target directory.
    let (target_dir, root) = if let Some(parent_query) = parent {
        let (parent_mc, ws_root) = resolve_charter_across_workspaces(ctx, parent_query)?;
        (sub_charter_dir(&ws_root, &parent_mc)?, ws_root)
    } else {
        (
            clearhead_cli::filesystem::charter_root(&ctx.data_dir),
            ctx.data_dir.clone(),
        )
    };

    let file_path = target_dir.join(format!("{}.md", filename));

    if file_path.exists() {
        anyhow::bail!("File already exists: {}", file_path.display());
    }

    // Preflight the template before creating the charter directory, files or sidecar.
    let template_actions = if let Some(name) = template {
        let data_root = clearhead_cli::filesystem::workspace_data_root(&root);
        let path =
            clearhead_cli::filesystem::templates::resolve_template(&target_dir, &data_root, name)
                .context("Failed to resolve template")?
                .ok_or_else(|| anyhow::anyhow!("Template '{}' not found", name))?;
        let scope = clearhead_cli::filesystem::templates::read_template_scope(&root)?;
        let steps = clearhead_cli::filesystem::templates::read_template_actions(&path, &scope)
            .context("Failed to read template")?;
        Some((name, steps))
    } else {
        None
    };

    let content = clearhead_core::format_charter(&charter);
    if dry_run {
        println!("{content}");
        if let Some(name) = template {
            println!("Would apply template '{name}'");
        }
        return Ok(());
    }

    if parent.is_some() {
        std::fs::create_dir_all(&target_dir)
            .with_context(|| format!("Failed to create directory '{}'", target_dir.display()))?;
    }
    clearhead_cli::filesystem::durability::atomic_write(&file_path, content)
        .context("Failed to write charter")?;

    // Always create the companion .actions file so the charter is immediately usable.
    let actions_path = target_dir.join(format!("{}.actions", filename));
    if !actions_path.exists() {
        clearhead_cli::filesystem::durability::atomic_write(&actions_path, "")
            .context("Failed to create actions file")?;
    }

    // Record the charter's identity in the sidecar so it self-identifies in the
    // data, independent of the filename (best-effort — a sidecar failure must
    // never fail charter creation).
    if let Err(e) = clearhead_cli::filesystem::sidecar::stamp_charter_id(&actions_path, id) {
        tracing::warn!(path = %actions_path.display(), error = %e, "Failed to record charter id in sidecar");
    }

    info!(title = %title, id = %id, path = %file_path.display(), "Charter created");
    emit(&VerbOutcome::Added {
        id: canonical_id(id),
    });

    if let Some((name, steps)) = template_actions {
        let instantiated =
            templates::instantiate_template(&steps.actions, |_| uuid::Uuid::now_v7(), None);

        super::save_file(
            &ctx.workspace_for_file(&actions_path),
            &actions_path,
            &instantiated,
        )?;

        println!(
            "Applied template '{}': {} action(s) to {}",
            name,
            instantiated.len(),
            actions_path.display()
        );
    }

    Ok(())
}

// ============================================================================
// archive charter
// ============================================================================

/// Archive a charter (or all closed/cancelled charters) into the `archive/` region.
///
/// Requires `state: Closed` or `state: Cancelled` in the charter frontmatter.
/// Open actions in the primary `.actions` file are a hard stop unless `force`
/// is true.
pub fn archive_charter(
    ctx: &CommandContext,
    query: &Option<String>,
    file: &Option<std::path::PathBuf>,
    closed: bool,
    force: bool,
    dry_run: bool,
) -> anyhow::Result<()> {
    use clearhead_cli::filesystem::{
        ArchiveCharterOptions, archive_charter as do_archive, archive_terminal_charters,
    };

    let opts = ArchiveCharterOptions { force, dry_run };

    if closed {
        let mut any = false;
        for (_, ws_dir) in ctx.workspace_dirs() {
            let results = archive_terminal_charters(&ws_dir, &opts)?;
            for r in &results {
                print_archive_result(r);
                any = true;
            }
        }
        if !any {
            println!("No closed or cancelled charters found to archive.");
        }
        return Ok(());
    }

    // Resolve query: from --file, explicit query, or error
    let q: String = if let Some(file_path) = file {
        let ws_dir = ctx.workspace_for_file(file_path);
        let mcs = clearhead_cli::filesystem::load_workspace(&ws_dir)?;
        let charter_root = clearhead_cli::filesystem::charter_root(&ws_dir);
        let mc_full = resolve_charter_by_file(&mcs, file_path, &charter_root)
            .ok_or_else(|| anyhow::anyhow!("No charter found for file: {}", file_path.display()))?;
        mc_full
            .alias
            .clone()
            .unwrap_or_else(|| mc_full.title.clone())
    } else {
        let query = query
            .as_deref()
            .context("Provide a charter name/alias/UUID, --file <path>, or --closed")?;
        super::resolver::reference_argument(ctx, query)?.into_owned()
    };

    for (_, ws_dir) in ctx.workspace_dirs() {
        match do_archive(&ws_dir, &q, &opts) {
            Ok(result) => {
                print_archive_result(&result);
                return Ok(());
            }
            Err(clearhead_cli::filesystem::ArchiveCharterError::NotFound(_)) => continue,
            Err(e) => return Err(e.into()),
        }
    }
    anyhow::bail!("Charter '{}' not found in any workspace", q)
}

fn print_archive_result(r: &clearhead_cli::filesystem::ArchiveCharterResult) {
    let prefix = if r.was_dry_run {
        "[dry-run] Would archive"
    } else {
        "Archived"
    };
    println!(
        "{} charter '{}': {} primary action(s), {} completed action(s) → {}",
        prefix,
        r.charter_name,
        r.primary_actions_swept,
        r.completed_actions_swept,
        r.archive_dir.display(),
    );
}

// ============================================================================
// rename charter
// ============================================================================

/// Give a charter a new alias and move everything that follows it: its files
/// and every reference, history included. Its calendar collection is named by
/// its id and stays; only the collection's display name changes.
pub fn rename_charter(
    ctx: &CommandContext,
    query: &str,
    alias: &str,
    dry_run: bool,
) -> anyhow::Result<()> {
    let mcs = ctx.load_charters()?;
    let charter_root = clearhead_cli::filesystem::charter_root(&ctx.data_dir);
    let target = find_target_charter(&mcs, Some(query), None, &charter_root)?;
    let old = target.alias.clone().unwrap_or_else(|| target.title.clone());
    let plan = clearhead_cli::filesystem::rename_charter(&ctx.data_dir, target.id, alias, dry_run)?;

    let verb = if dry_run { "Would rename" } else { "Renamed" };
    println!("{verb} charter '{old}' → '{alias}'");
    for (from, to) in &plan.moves {
        println!("  {from} → {to}");
    }
    let moved: std::collections::HashSet<&str> =
        plan.moves.iter().map(|(from, _)| from.as_str()).collect();
    for path in plan
        .rewrites
        .iter()
        .filter(|path| !moved.contains(path.as_str()))
    {
        println!("  rewrote references in {path}");
    }
    if !dry_run {
        ctx.refresh_collection_displaynames();
    }
    Ok(())
}

// ============================================================================
// update charter
// ============================================================================

/// Update a charter's metadata fields (state, title, alias).
///
/// Errors if the charter has no `.md` file — use `close charter` to set state
/// on an implicit charter (it will create the file).
pub fn update_charter(
    ctx: &CommandContext,
    query: &str,
    state: &Option<crate::argparser::CharterStateArg>,
    title: &Option<String>,
    alias: &Option<String>,
    dry_run: bool,
) -> anyhow::Result<()> {
    use clearhead_core::CharterUpdate;

    let mcs = ctx.load_charters()?;
    let charter_root = clearhead_cli::filesystem::charter_root(&ctx.data_dir);
    let mc_full = find_target_charter(&mcs, Some(query), None, &charter_root)?;
    let current = Charter::from(mc_full.clone());

    let md_path_rel = mc_full.md_file.as_ref().ok_or_else(|| {
        anyhow::anyhow!(
            "Charter '{}' has no .md file; use 'close charter' to create one",
            current.title
        )
    })?;
    let md_path = charter_root.join(md_path_rel);

    // The text and its revision come from this one read. Core edits only the
    // requested source fields, preserving unknown frontmatter and omitting no
    // defaults; delivery rejects a concurrent change to this exact revision.
    let document = clearhead_cli::filesystem::read_charter_document(&ctx.data_dir, &md_path)?;
    let existing = document
        .content()
        .ok_or_else(|| anyhow::anyhow!("Charter document '{}' is missing", md_path.display()))?;
    let formatted = clearhead_core::edit_charter_document(
        existing,
        &CharterUpdate {
            state: state.map(|s| s.into()),
            title: title.clone(),
            alias: alias.clone(),
        },
    )
    .map_err(anyhow::Error::msg)?;
    let updated = clearhead_core::parse_charter(&formatted)
        .map_err(anyhow::Error::msg)?
        .into_charter(current.id);

    if dry_run {
        println!("Would write to {}:\n{}", md_path.display(), formatted);
        return Ok(());
    }

    clearhead_cli::filesystem::write_charter_document(&ctx.data_dir, &document, &formatted)
        .with_context(|| format!("Failed to write '{}'", md_path.display()))?;

    info!(charter = %updated.title, path = %md_path.display(), state = ?updated.state, "Charter updated");

    if let Some(new_state) = &updated.state {
        println!("Charter '{}' updated: state → {}", updated.title, new_state);
    } else {
        println!("Charter '{}' updated.", updated.title);
    }

    // Renaming a charter renames its calendar collection's *display name*, not
    // the collection path: the vdir metadata file is what calendar clients and
    // `vdirsyncer metasync` read.
    if alias.is_some() {
        ctx.refresh_collection_displaynames();
    }

    Ok(())
}

// ============================================================================
// close charter
// ============================================================================

/// Close a charter by setting its state to Closed.
///
/// If the charter already has a `.md` file, updates it in place.
/// If not (implicit charter), creates a minimal `.md` file alongside the
/// existing `.actions` file.
pub fn close_charter(
    ctx: &CommandContext,
    query: Option<&str>,
    file: Option<&std::path::Path>,
    dry_run: bool,
) -> anyhow::Result<()> {
    use clearhead_core::CharterUpdate;
    let ws_root = file
        .map(|f| ctx.workspace_for_file(f))
        .unwrap_or_else(|| ctx.data_dir.clone());
    let mcs = clearhead_cli::filesystem::load_workspace(&ws_root)?;
    let charter_root = clearhead_cli::filesystem::charter_root(&ws_root);
    let mc_full = find_target_charter(&mcs, query, file, &charter_root)?;
    let current = Charter::from(mc_full.clone());

    let (md_path, _) = charter_md_path(mc_full, &charter_root, &current.title);
    let document = clearhead_cli::filesystem::read_charter_document(&ws_root, &md_path)?;
    let is_new = document.is_missing();
    let formatted = match document.content() {
        Some(existing) => clearhead_core::edit_charter_document(
            existing,
            &CharterUpdate {
                state: Some(CharterState::Closed),
                ..Default::default()
            },
        )
        .map_err(anyhow::Error::msg)?,
        // Creating a whole document is the one write path that persists an id.
        // Keep it minimal so derived alias/parent defaults do not become a
        // second, colliding explicit charter.
        None => format!(
            "---\nid: {}\nstate: Closed\n---\n# {}\n",
            current.id, current.title
        ),
    };
    let updated = clearhead_core::parse_charter(&formatted)
        .map_err(anyhow::Error::msg)?
        .into_charter(current.id);

    if dry_run {
        let verb = if is_new {
            "Would create"
        } else {
            "Would update"
        };
        println!("{} {}:\n{}", verb, md_path.display(), formatted);
        return Ok(());
    }

    clearhead_cli::filesystem::write_charter_document(&ws_root, &document, &formatted)
        .with_context(|| format!("Failed to write '{}'", md_path.display()))?;

    info!(charter = %updated.title, path = %md_path.display(), created = is_new, "Charter closed");

    let verb = if is_new { "created" } else { "updated" };
    println!(
        "Charter '{}' closed: {} {}",
        updated.title,
        verb,
        md_path.display()
    );

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use clearhead_core::MarkdownCharter;

    #[test]
    fn missing_uuid_reference_never_title_searches() {
        let ghost = uuid::Uuid::now_v7();
        let title = format!("Notes on #{ghost} and URN:UUID:{ghost}");
        let queries = [
            format!("#{ghost}"),
            format!("urn:uuid:{ghost}"),
            format!("URN:UUID:{ghost}"),
            ghost.to_string(),
        ];
        let decoy = Charter {
            title,
            ..Default::default()
        };
        let markdown = vec![MarkdownCharter::from(decoy.clone())];
        for query in queries {
            assert!(
                resolve_charter(std::slice::from_ref(&decoy), &query)
                    .unwrap()
                    .is_none(),
                "{query}"
            );
            assert!(
                crate::cli::action::resolve_markdown_charter(&markdown, &query)
                    .unwrap()
                    .is_none(),
                "{query}"
            );
        }
    }

    #[test]
    fn hierarchical_table_keeps_ambiguous_children_as_roots() {
        for reference in ["#0195", "duplicate", "missing"] {
            let mut charters = vec![
                Charter {
                    id: "01951111-0000-7000-8000-000000000001".parse().unwrap(),
                    title: "B parent".into(),
                    alias: Some("duplicate".into()),
                    ..Default::default()
                },
                Charter {
                    id: "01952222-0000-7000-8000-000000000002".parse().unwrap(),
                    title: "C parent".into(),
                    alias: Some("duplicate".into()),
                    ..Default::default()
                },
                Charter {
                    title: "A child".into(),
                    parent: Some(reference.into()),
                    ..Default::default()
                },
            ];
            for _ in 0..2 {
                let sorted = sort_charters_hierarchically(&charters);
                assert_eq!(sorted.len(), 3);
                assert_eq!(sorted[0].title, "A child", "must sort as a root");
                charters.reverse();
            }
        }
    }

    /// A charter with no `.md` yet, anchored on the given actions file.
    fn charter_needing_md(actions_file: &str) -> MarkdownCharter {
        let mut mc = MarkdownCharter::from(Charter {
            base: None,
            predecessors: vec![],
            id: uuid::Uuid::nil(),
            title: "Platform".to_string(),
            habits: vec![],
            description: None,
            alias: None,
            parent: None,
            objectives: None,
            state: None,
            plans: vec![],
            actions: vec![],
        });
        mc.actions_file = Some(PathBuf::from(actions_file));
        mc.md_file = None;
        mc
    }

    #[test]
    fn root_primary_charter_pairs_with_readme() {
        // The workspace root's next.actions pairs with README.md in every scope.
        let root = Path::new("/repo/.clearhead/charters");
        let (path, is_new) = charter_md_path(&charter_needing_md("next.actions"), root, "Platform");
        assert!(is_new);
        assert_eq!(path, root.join("README.md"));
    }

    #[test]
    fn nested_primary_charter_pairs_with_readme() {
        let root = Path::new("/repo/.clearhead/charters");
        let (path, _) = charter_md_path(&charter_needing_md("lsp/next.actions"), root, "Lsp");
        assert_eq!(path, root.join("lsp").join("README.md"));
    }

    #[test]
    fn named_charter_pairs_with_stem_md() {
        let root = Path::new("/repo/.clearhead/charters");
        let (path, _) = charter_md_path(&charter_needing_md("health.actions"), root, "Health");
        assert_eq!(path, root.join("health.md"));
    }

    #[test]
    fn existing_md_file_is_used_verbatim() {
        let root = Path::new("/repo/.clearhead/charters");
        let mut mc = charter_needing_md("next.actions");
        mc.md_file = Some(PathBuf::from("README.md"));
        let (path, is_new) = charter_md_path(&mc, root, "Platform");
        assert!(!is_new);
        assert_eq!(path, root.join("README.md"));
    }
}
