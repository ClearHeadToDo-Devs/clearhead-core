use anyhow::Context;
use tracing::debug;

use crate::cli::{
    CommandContext, parse_content_for_mutation, parse_content_for_read, parse_content_for_rewrite,
    read_input, write_or_print,
};

pub fn format_file(
    ctx: &CommandContext,
    path: &Option<std::path::PathBuf>,
    write: bool,
    style: &Option<crate::argparser::Style>,
    indent_style: &Option<crate::argparser::Indent>,
    indent_width: &Option<usize>,
) -> anyhow::Result<()> {
    let input_file = path.as_ref();
    debug!(input_file = ?input_file, write = write, "Executing Format File");
    let content = read_input(input_file)?;
    let source = source_label(input_file);
    // Formatting is a rewrite even when emitted to stdout: callers may pipe
    // that output over the source. Never serialize parser recovery.
    let document = parse_content_for_rewrite(&content, &source, "format file")?;

    let (config_indent_style, config_indent_width) = ctx.indent_config();

    let resolved_indent_style = indent_style
        .map(|i| i.into())
        .unwrap_or(config_indent_style);

    let resolved_indent_width = indent_width.unwrap_or(config_indent_width);

    let format_config = clearhead_cli::FormatConfig {
        style: style
            .map(|s| s.into())
            .unwrap_or(clearhead_cli::FormatStyle::Compact),
        indent_style: resolved_indent_style,
        indent_width: resolved_indent_width,
        include_id: true,
    };

    let formatted = clearhead_cli::format_trusted_source(&document, Some(format_config))
        .map_err(|e| anyhow::anyhow!(e))?;

    write_or_print(&formatted, write, input_file)?;
    Ok(())
}

pub fn lint_file(
    ctx: &CommandContext,
    path: &Option<std::path::PathBuf>,
    fix: bool,
) -> anyhow::Result<()> {
    let input_file = path.as_ref();
    debug!(input_file = ?input_file, fix, "Executing Lint File");
    if fix && input_file.is_none() {
        anyhow::bail!("--fix rewrites a file in place; name the file to lint");
    }
    let content = read_input(input_file)?;

    let parsed = clearhead_cli::get_parsed_document(&content)
        .map_err(|e| anyhow::anyhow!("Failed to parse document: {}", e))?;

    let mut results = clearhead_cli::lint_document(&parsed);
    let path = input_file
        .map(|path| path.as_path())
        .unwrap_or_else(|| std::path::Path::new("stdin.actions"));
    let root = ctx.workspace_for_file(path);
    let role = crate::filesystem::action_files::role_path(&root, path);
    let workspace = lint_ancestors(&parsed, &root, &role)?;
    if let Some(file) = input_file.filter(|_| fix) {
        let fixed =
            clearhead_core::workspace::predecessors::fix_bare_uuid_references(&content, &workspace);
        if fixed != content {
            let source = source_label(input_file);
            // Never write a fix the parser would have to recover from.
            parse_content_for_rewrite(&fixed, &source, "lint file --fix")?;
            crate::filesystem::durability::atomic_write(file, fixed.as_bytes())
                .with_context(|| format!("Failed to write {source}"))?;
            // Report against the rewritten file, in the same scope.
            return lint_file(ctx, &Some(file.clone()), false);
        }
    }
    for diagnostic in
        workspace
            .into_iter()
            .chain(clearhead_core::workspace::habit_files::lint_action_file(
                &parsed,
                &role,
                &chrono::Local::now().fixed_offset(),
            ))
    {
        match diagnostic.severity {
            clearhead_cli::LintSeverity::Error => results.errors.push(diagnostic),
            _ => results.warnings.push(diagnostic),
        }
    }

    if results.errors.is_empty() && results.warnings.is_empty() && results.info.is_empty() {
        println!("no issues found");
        return Ok(());
    }

    let has_errors = !results.errors.is_empty();
    for diag in results {
        let severity_str = match diag.severity {
            clearhead_cli::LintSeverity::Error => "ERROR",
            clearhead_cli::LintSeverity::Warning => "WARN",
            clearhead_cli::LintSeverity::Info => "INFO",
        };

        let file_str = input_file
            .map(|p| p.display().to_string())
            .unwrap_or_else(|| "<stdin>".to_string());
        println!(
            "{}:{}:{}: {}: {} [{}]",
            file_str,
            diag.range.start_row + 1,
            diag.range.start_col + 1,
            severity_str,
            diag.message,
            diag.code
        );
    }

    if has_errors {
        tracing::warn!("Linting failed with errors");
        anyhow::bail!("Linting failed with errors");
    }
    Ok(())
}

fn lint_ancestors(
    doc: &clearhead_core::ParsedDocument,
    root: &std::path::Path,
    role: &std::path::Path,
) -> anyhow::Result<Vec<clearhead_core::workspace::actions::LintDiagnostic>> {
    use clearhead_core::workspace::{
        actions::LintDiagnostic,
        predecessors::{PredecessorScope, REFERENCE_CODES},
    };

    if !doc.syntax_errors.is_empty() {
        return Ok(Vec::new());
    }
    if let Some(relative) = crate::filesystem::action_files::workspace_lint_path(role) {
        return Ok(crate::filesystem::read_workspace(root)?
            .findings
            .into_iter()
            .filter(|finding| {
                REFERENCE_CODES.contains(&finding.code.as_str()) && finding.path == relative
            })
            .filter_map(|finding| {
                let range = finding.range?;
                Some(if finding.code.starts_with('E') {
                    LintDiagnostic::error(&finding.code, finding.message, range)
                } else {
                    LintDiagnostic::warning(&finding.code, finding.message, range)
                })
            })
            .collect());
    }
    // History and standalone inputs aren't in the active assembly. Check the
    // supplied tree explicitly, with workspace candidates when it has an owner.
    let scope = if role.starts_with("archive") || role.starts_with("charters") {
        PredecessorScope::new(&crate::filesystem::read_workspace(root)?.charters)
    } else {
        PredecessorScope::default()
    };
    Ok(scope.lint_document(doc))
}

pub fn normalize_file(
    ctx: &CommandContext,
    path: &Option<std::path::PathBuf>,
    write: bool,
    no_format: bool,
) -> anyhow::Result<()> {
    let input_file = path.as_ref();
    debug!(input_file = ?input_file, write = write, "Executing Normalize File");
    // An implicit charter (specifications/workspace.md) has no `.md` file to
    // read: its `.actions` sibling is the only evidence it exists. Materialize
    // it with `add charter`'s defaults rather than failing on a bare "no such
    // file", so the fix this same command's own error message names actually
    // works (see the `--charter` no-id error in cli/query.rs and the matching
    // `doctor` warning).
    if let Some(md_path) =
        input_file.filter(|path| path.extension().is_some_and(|ext| ext == "md") && !path.exists())
    {
        return materialize_implicit_charter(md_path, write);
    }
    let content = read_input(input_file)?;
    let source = source_label(input_file);
    // Charter documents are Markdown, not actions DSL. Normalize their
    // identity surgically so unmodelled frontmatter and log text survive.
    if input_file.is_some_and(|path| path.extension().is_some_and(|ext| ext == "md")) {
        let document = clearhead_core::workspace::parse_charter(&content)
            .map_err(|error| anyhow::anyhow!("Cannot normalize charter {source}: {error}"))?;
        let output = if document.id.is_some() {
            content
        } else {
            let id = charter_sidecar_id(input_file.unwrap())?.unwrap_or_else(uuid::Uuid::now_v7);
            // Insert only the missing field; do not round-trip the document.
            stamp_charter_id(&content, id)?
        };
        // Never persist a stamped document that the charter codec cannot read
        // back with the intended identity (e.g. unusual YAML key syntax).
        let stamped = clearhead_core::workspace::parse_charter(&output).map_err(|error| {
            anyhow::anyhow!("Cannot normalize charter {source}: {error}; file not modified")
        })?;
        anyhow::ensure!(
            stamped.id.is_some(),
            "Cannot normalize charter {source}: id was not stamped; file not modified"
        );
        return write_or_print(&output, write, input_file);
    }
    let document = parse_content_for_rewrite(&content, &source, "normalize file")?;

    let output = if no_format {
        clearhead_cli::format_trusted_source(&document, None).map_err(|e| anyhow::anyhow!(e))?
    } else {
        let (resolved_indent_style, resolved_indent_width) = ctx.indent_config();

        let format_config = clearhead_cli::FormatConfig {
            style: clearhead_cli::FormatStyle::Compact,
            indent_style: resolved_indent_style,
            indent_width: resolved_indent_width,
            include_id: true,
        };
        clearhead_cli::format_trusted_source(&document, Some(format_config))
            .map_err(|e| anyhow::anyhow!(e))?
    };

    write_or_print(&output, write, input_file)?;
    if write
        && let Some(file_path) = input_file
        && let Err(e) = super::update_sidecar(file_path, document.actions())
    {
        tracing::warn!(path = %file_path.display(), error = %e, "Failed to update sidecar");
    }
    Ok(())
}

/// A charter is implicit when its `.md` is absent but the document/actions
/// pairing rule (`README.md` ↔ `next.actions`, or same-stem otherwise —
/// [`clearhead_core::workspace::actions_anchor_for_document`]) finds an
/// `.actions`, `.completed.actions`, or `.upcoming.actions` sibling. Returns
/// the stem to seed the new document's alias and title with: the directory
/// name for `README.md`, the file stem otherwise. The *workspace* root
/// (bare `README.md` at the charter tree's own root, no parent directory) is
/// excluded — its missing document is `clearhead init`'s job, not this one's,
/// per 01a0dab7's exclusion of root identity.
fn implicit_charter_stem(md_path: &std::path::Path) -> Option<String> {
    use clearhead_core::workspace::actions_anchor_for_document;

    let is_readme = md_path.file_name().and_then(|n| n.to_str()) == Some("README.md");
    let dir = md_path.parent().unwrap_or_else(|| std::path::Path::new(""));
    if is_readme && dir.as_os_str().is_empty() {
        return None;
    }
    let anchor = actions_anchor_for_document(md_path)?;
    let anchor_stem = anchor.file_stem()?.to_str()?;
    [
        "actions",
        "habits.actions",
        "completed.actions",
        "upcoming.actions",
    ]
    .iter()
    .any(|ext| anchor.with_extension(ext).exists())
    .then(|| {
        if is_readme {
            dir.file_name()
                .and_then(|n| n.to_str())
                .unwrap_or(anchor_stem)
                .to_string()
        } else {
            anchor_stem.to_string()
        }
    })
}

/// Create the `.md` for an implicit charter, so a durable id can be stamped
/// once instead of failing with "no such file". Defaults mirror `add charter`:
/// a fresh id, alias and title from the stem, state `New` — reusing that
/// scaffold rather than inventing a second one. A sidecar-recorded id (left by
/// an earlier `close charter`/`jot` on this same implicit charter) is adopted
/// instead of a fresh one, per Concept Identity: an id is never reinvented
/// once persisted.
fn materialize_implicit_charter(md_path: &std::path::PathBuf, write: bool) -> anyhow::Result<()> {
    let stem = implicit_charter_stem(md_path).ok_or_else(|| {
        anyhow::anyhow!(
            "Cannot normalize charter {}: file not found",
            md_path.display()
        )
    })?;
    let id = charter_sidecar_id(md_path)?.unwrap_or_else(uuid::Uuid::now_v7);
    let charter = super::charter::new_charter(id, &stem, Some(stem.clone()), None);
    let output = clearhead_core::format_charter(&charter);
    write_or_print(&output, write, Some(md_path))
}

fn charter_sidecar_id(path: &std::path::Path) -> anyhow::Result<Option<uuid::Uuid>> {
    let actions = if path.file_name().is_some_and(|name| name == "README.md") {
        path.with_file_name("next.actions")
    } else {
        path.with_extension("actions")
    };
    let sidecar = clearhead_core::workspace::sidecar_path(&actions);
    Ok(clearhead_cli::filesystem::sidecar::read_sidecar(&sidecar)?
        .charter
        .and_then(|charter| charter.id))
}

fn stamp_charter_id(content: &str, id: uuid::Uuid) -> anyhow::Result<String> {
    let leading = content.len() - content.trim_start().len();
    let start = &content[leading..];
    let opening = start.find('\n').and_then(|end| {
        (start[..end].trim_end() == "---").then_some((
            end + 1,
            if start.as_bytes()[end - 1] == b'\r' {
                "\r\n"
            } else {
                "\n"
            },
        ))
    });
    if let Some((opening_len, newline)) = opening {
        let split = leading + opening_len;
        let mut offset = split;
        for line in content[split..].split_inclusive('\n') {
            if line.trim_end() == "---" {
                break;
            }
            if line.starts_with("id:") {
                // A present but null identity is still missing; replace its
                // value rather than introducing a duplicate YAML key.
                let end = offset + line.trim_end_matches(['\r', '\n']).len();
                let value_start = offset + 3;
                let scalar_start = value_start + content[value_start..end].len()
                    - content[value_start..end].trim_start().len();
                let value = &content[scalar_start..end];
                let scalar_len = if value.is_empty() || value.starts_with('#') {
                    0
                } else if value.starts_with("null") {
                    4
                } else if value.starts_with('~') {
                    1
                } else {
                    anyhow::bail!(
                        "Cannot normalize charter: unsupported null id syntax; file not modified"
                    );
                };
                let suffix = &content[scalar_start + scalar_len..end];
                anyhow::ensure!(
                    suffix.is_empty()
                        || suffix.starts_with(char::is_whitespace)
                        || suffix.starts_with('#'),
                    "Cannot normalize charter: ambiguous id value; file not modified"
                );
                return Ok(format!(
                    "{}{}{}",
                    &content[..scalar_start],
                    id,
                    &content[scalar_start + scalar_len..]
                ));
            }
            offset += line.len();
        }
        Ok(format!(
            "{}id: {id}{newline}{}",
            &content[..split],
            &content[split..]
        ))
    } else {
        let newline = if content.contains("\r\n") {
            "\r\n"
        } else {
            "\n"
        };
        Ok(format!(
            "---{newline}id: {id}{newline}---{newline}{content}"
        ))
    }
}

pub fn patch_file(
    primary: &std::path::PathBuf,
    secondary: &std::path::PathBuf,
    write: bool,
) -> anyhow::Result<()> {
    use std::fs;

    debug!(primary = %primary.display(), secondary = %secondary.display(), write = write, "Executing Patch File");
    let primary_content = fs::read_to_string(primary).context("Failed to read primary file")?;
    let secondary_content =
        fs::read_to_string(secondary).context("Failed to read secondary file")?;

    let mut primary_actions = if write {
        parse_content_for_mutation(
            &primary_content,
            &primary.display().to_string(),
            "patch file",
        )?
    } else {
        parse_content_for_read(
            &primary_content,
            &primary.display().to_string(),
            "patch file",
        )?
    };
    let secondary_actions = parse_content_for_read(
        &secondary_content,
        &secondary.display().to_string(),
        "patch file",
    )?;

    clearhead_cli::patch_action_list(&mut primary_actions, &secondary_actions);

    let formatted = clearhead_cli::format(
        &primary_actions,
        clearhead_cli::OutputFormat::Actions,
        None,
        None,
    )
    .map_err(|e| anyhow::anyhow!(e))?;

    write_or_print(&formatted, write, Some(primary))?;
    Ok(())
}

fn source_label(path: Option<&std::path::PathBuf>) -> String {
    path.map(|p| p.display().to_string())
        .unwrap_or_else(|| "stdin".to_string())
}
