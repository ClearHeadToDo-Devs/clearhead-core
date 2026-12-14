//! Exports: `clearhead export workspace` (whole-workspace RDF) and
//! `clearhead export plans` (one-way iCalendar).
//!
//! The exported bytes are Core's canonical projection of the validated
//! plaintext workspace (assembled by [`crate::query::dataset`]) — a deterministic,
//! replaceable publication snapshot. This module owns only invocation
//! concerns: format selection, stdout-vs-file output, and failure context.
//! No semantic mapping lives here.

use std::fs;
use std::path::Path;

use anyhow::{Context as _, anyhow};
use clearhead_core::rdf::{self, RdfFormat};
use tracing::{debug, info};

use crate::argparser::RdfExportFormat;
use crate::cli::{CommandContext, load_file_for_read, parse_content_for_read, read_input};

/// Export the workspace's canonical RDF dataset. TriG is the default: a
/// dataset syntax that preserves each workspace's stable named graph, so the
/// export round-trips into any RDF dataset-aware store.
pub fn workspace(
    ctx: &CommandContext,
    format: Option<RdfExportFormat>,
    output: Option<&Path>,
) -> anyhow::Result<()> {
    let rdf_format = match format.unwrap_or(RdfExportFormat::Trig) {
        RdfExportFormat::Trig => RdfFormat::TriG,
        RdfExportFormat::Nquads => RdfFormat::NQuads,
        RdfExportFormat::Jsonld => RdfFormat::JsonLd,
        RdfExportFormat::Turtle => RdfFormat::Turtle,
    };
    let quads = crate::query::dataset::assemble_dataset(ctx)?.quads;
    let text = rdf::serialize(&quads, rdf_format)
        .map_err(|e| anyhow!("Failed to serialize the workspace dataset: {e}"))?;
    match output {
        Some(path) => std::fs::write(path, &text)
            .with_context(|| format!("Failed to write {}", path.display())),
        None => crate::stdout::write_stdout(text.as_bytes()),
    }
}

/// One-way iCalendar export of actions (Decision 55): `clearhead export plans`.
pub fn plans(
    ctx: &CommandContext,
    reference: &Option<String>,
    output: &Option<std::path::PathBuf>,
    open_only: bool,
    recursive: bool,
) -> anyhow::Result<()> {
    use crate::environment_reader::resolve_file_path;
    use clearhead_core::reference::{
        ReferenceOptions, ReferenceTarget, filter_model_for_action, filter_model_for_charter,
        filter_model_for_plan, resolve_reference,
    };

    debug!(reference = ?reference, output = ?output, open_only = open_only, recursive = recursive, "Executing Export Plans");

    let model = if let Some(reference) = reference {
        if reference == "-" {
            let content = read_input(None)?;
            let actions = parse_content_for_read(&content, "stdin", "export plans")?;
            let charter = clearhead_core::workspace::actions::convert::from_actions_with_charter(
                &actions,
                "stdin".to_string(),
            );
            clearhead_core::DomainModel {
                objectives: vec![],
                charters: vec![charter],
            }
        } else if reference.ends_with(".actions") {
            let resolved = resolve_file_path(reference, &ctx.data_dir);
            let actions = load_file_for_read(
                &ctx.workspace_for_file(&resolved),
                &resolved,
                "export plans",
            )?;
            let relative = resolved.strip_prefix(&ctx.data_dir).unwrap_or(&resolved);
            let charter_name = clearhead_core::infer_charter_name(relative)
                .unwrap_or_else(|| "unknown".to_string());
            let charter = clearhead_core::workspace::actions::convert::from_actions_with_charter(
                &actions,
                charter_name,
            );

            clearhead_core::DomainModel {
                objectives: vec![],
                charters: vec![charter],
            }
        } else {
            let model = ctx.load_model()?;
            let target = resolve_reference(&model, reference, &ReferenceOptions::default())?;
            match target {
                ReferenceTarget::Charter(id) => filter_model_for_charter(&model, id, recursive),
                ReferenceTarget::Plan(id) => filter_model_for_plan(&model, id),
                ReferenceTarget::Action(id) => filter_model_for_action(&model, id),
            }
        }
    } else {
        ctx.load_model()?
    };

    let icalendar =
        clearhead_cli::format_as_icalendar(&model, open_only).map_err(|e| anyhow::anyhow!(e))?;

    if let Some(output_path) = output {
        info!(output_path = %output_path.display(), "Writing iCalendar export to file");
        fs::write(output_path, icalendar).context("Failed to write to file")?;
    } else {
        println!("{}", icalendar);
    }
    Ok(())
}
