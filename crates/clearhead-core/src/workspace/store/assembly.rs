//! Pure workspace assembly from host-supplied inventories and immutable bytes.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};

use uuid::Uuid;

use super::WorkspaceError;
use super::findings::Finding;
use super::load::WorkspaceRead;
use super::pathing::{
    charter_collection, document_anchor_for_actions, infer_charter_name_for_workspace,
    infer_parent_charter_name_for_workspace,
};
use crate::domain::{Charter, DomainModel, Objective, PredecessorRef};
use crate::reference::ReferenceTarget;
use crate::workspace::actions::convert::from_actions_with_charter;
use crate::workspace::actions::repository::SourcedAction;
use crate::workspace::actions::{LintDiagnostic, LintSeverity, TrustedDocument};
use crate::workspace::calendar::ics::parse_ics;
use crate::workspace::charter::{
    CharterIdSource, MarkdownCharter, frontmatter_has_parent_key, implicit_charter, parse_charter,
};
use crate::workspace::objective::{objective_file_name, parse_objective};
use crate::workspace::predecessors::PredecessorScope;
use crate::workspace::resource::{
    MountId, MountInventory, MountReadEvidence, WorkspaceMounts, WorkspacePath,
};
use crate::workspace::sidecar::{
    ActionMeta, CharterMetadata, hydrate_actions_map, parse_sidecar, sidecar_path,
};

/// Host-neutral evidence required for workspace assembly.
#[derive(Clone, Debug)]
pub struct WorkspaceAssemblyInput {
    /// Persisted name of the workspace's single root charter.
    pub root_charter: String,
    pub inventory: WorkspaceMounts<MountInventory>,
    pub reads: WorkspaceMounts<MountReadEvidence>,
    /// Shell-minted ephemeral ids, keyed by charter document path relative to
    /// the charter root (e.g. `README.md`, `someday/README.md`). One per charter
    /// document the host inventoried; a declared id never reads it. Supplying
    /// these keeps Core free of the clock and RNG (I1, I3).
    pub charter_ids: HashMap<PathBuf, Uuid>,
    /// The host's clock, for lint rules that depend on the date (W019).
    pub now: chrono::DateTime<chrono::FixedOffset>,
}

impl WorkspaceAssemblyInput {
    fn workspace_text(&self, path: &Path) -> Result<Option<&str>, String> {
        let logical = workspace_path(path)?;
        let Some(resource) = self.reads.workspace.snapshot.resource(&logical) else {
            return Ok(None);
        };
        std::str::from_utf8(resource.bytes())
            .map(Some)
            .map_err(|error| error.to_string())
    }

    fn plan_text(&self, path: &WorkspacePath) -> Result<Option<&str>, String> {
        let reads = self
            .reads
            .external_plans
            .as_ref()
            .unwrap_or(&self.reads.workspace);
        let Some(resource) = reads.snapshot.resource(path) else {
            return Ok(None);
        };
        std::str::from_utf8(resource.bytes())
            .map(Some)
            .map_err(|error| error.to_string())
    }

    fn workspace_files(&self) -> impl Iterator<Item = &WorkspacePath> {
        self.inventory.workspace.files.paths()
    }

    fn effective_plan_inventory(&self) -> (&MountInventory, MountId) {
        match self.inventory.external_plans.as_ref() {
            Some(inventory) => (inventory, MountId::ExternalPlans),
            None => (&self.inventory.workspace, MountId::Workspace),
        }
    }
}

/// Assemble the file-layer workspace without touching a host.
pub fn assemble_workspace(input: &WorkspaceAssemblyInput) -> Result<WorkspaceRead, WorkspaceError> {
    let root_charter = input.root_charter.as_str();
    let mut findings = read_failure_findings(input);
    // Ordered by name, so every load returns charters in one order.
    let mut charters: BTreeMap<String, MarkdownCharter> = BTreeMap::new();
    let mut path_for_name: HashMap<String, PathBuf> = HashMap::new();
    let sidecars = parse_sidecars(input, &mut findings);
    // Live metadata only: an archived sidecar never hydrates an active action.
    let action_meta = union_action_meta(
        sidecars
            .iter()
            .filter(|(path, _)| path.as_str().starts_with("charters/"))
            .map(|(_, metadata)| metadata),
    );

    for relative in action_files(input) {
        let Some(name) = infer_charter_name_for_workspace(&relative, root_charter) else {
            findings.push(Finding::violation(
                "charter-name-unresolved",
                &relative,
                "failed to infer a charter name from the file path; file skipped",
            ));
            continue;
        };
        let action_source = match input.workspace_text(&Path::new("charters").join(&relative)) {
            Ok(Some(source)) => source,
            Ok(None) => continue,
            Err(error) => {
                findings.push(Finding::violation(
                    "unreadable-file",
                    &relative,
                    format!("could not decode file as UTF-8: {error}; file skipped"),
                ));
                continue;
            }
        };
        let parsed_doc = match crate::workspace::parse_document(action_source) {
            Ok(doc) => doc,
            Err(error) => {
                findings.push(Finding::violation(
                    "unparseable-file",
                    &relative,
                    format!("could not parse file: {error}; file skipped"),
                ));
                continue;
            }
        };
        let parsed_doc = match TrustedDocument::try_from(parsed_doc) {
            Ok(document) => document.into_parsed(),
            Err(error) => {
                findings.push(quarantine_finding(&relative, &error.issues));
                continue;
            }
        };

        for diagnostic in crate::workspace::habit_files::lint_action_file(
            &parsed_doc,
            &Path::new("charters").join(&relative),
            &input.now,
        ) {
            findings.push(finding_from_lint_diagnostic(&relative, diagnostic));
        }
        let source_map = parsed_doc.source_map;
        let mut sourced: Vec<SourcedAction> = parsed_doc
            .actions
            .into_iter()
            .map(|mut action| {
                if action.charter.is_none() {
                    action.charter = Some(name.clone());
                }
                let metadata = source_map.get(&action.id).cloned();
                SourcedAction {
                    action,
                    source_metadata: metadata,
                }
            })
            .collect();
        hydrate_actions_map(&mut sourced, &action_meta);
        let is_habits = matches!(
            crate::workspace::action_files::classify_action_file(&relative),
            Some((_, crate::workspace::action_files::ActionFileRole::Habits))
        );
        if is_habits {
            let anchor = crate::workspace::action_files::actions_anchor(&relative).unwrap();
            let charter = charters.entry(name.clone()).or_insert_with(|| {
                let mut charter = MarkdownCharter::from(implicit_charter(&name));
                charter.actions_file = Some(anchor.clone());
                charter
            });
            charter.habits_file = Some(relative.clone());
            let definitions = sourced.iter().map(|s| s.action.clone()).collect::<Vec<_>>();
            charter.habits = crate::workspace::habit_files::habits_from_actions(&definitions);
            charter.habit_sources = sourced
                .into_iter()
                .filter_map(|s| s.source_metadata.map(|metadata| (s.action.id, metadata)))
                .collect();
            path_for_name.entry(name).or_insert(anchor);
            continue;
        }
        let base: Charter = from_actions_with_charter(
            &sourced
                .iter()
                .map(|sourced| sourced.action.clone())
                .collect::<Vec<_>>(),
            name.clone(),
        );
        let mut charter = MarkdownCharter::from(base);
        charter.actions_file = Some(relative.clone());
        charter.actions = sourced;
        charters.entry(name.clone()).or_insert(charter);
        path_for_name.entry(name).or_insert(relative);
    }

    let mut template_documents = Vec::new();
    for path in input.workspace_files().filter(|path| {
        path.as_str().ends_with(".actions")
            && crate::workspace::action_files::resource_role(Path::new(path.as_str()))
                == crate::workspace::action_files::ResourceRole::Template
            && !has_hidden_component(path.as_str())
    }) {
        let relative = Path::new(path.as_str());
        if let Ok(Some(source)) = input.workspace_text(relative)
            && let Ok(doc) = crate::workspace::parse_document(source)
        {
            for diagnostic in
                crate::workspace::habit_files::lint_action_file(&doc, relative, &input.now)
            {
                findings.push(finding_from_lint_diagnostic(relative, diagnostic));
            }
            template_documents.push((relative, doc));
        }
    }

    let mut explicit_parent_charters = HashSet::new();
    for relative in charter_files(input) {
        let Some(name) = infer_charter_name_for_workspace(&relative, root_charter) else {
            findings.push(Finding::violation(
                "charter-name-unresolved",
                &relative,
                "failed to infer a charter name from the file path; file skipped",
            ));
            continue;
        };
        let content = match input.workspace_text(&Path::new("charters").join(&relative)) {
            Ok(Some(content)) => content,
            Ok(None) => continue,
            Err(error) => {
                findings.push(Finding::violation(
                    "unreadable-file",
                    &relative,
                    format!("could not decode file as UTF-8: {error}; file skipped"),
                ));
                continue;
            }
        };
        if frontmatter_has_parent_key(content) {
            explicit_parent_charters.insert(name.clone());
        }
        let document = match parse_charter(content) {
            Ok(document) => document,
            Err(error) => {
                findings.push(Finding::violation(
                    "unparseable-file",
                    &relative,
                    format!("could not parse charter frontmatter: {error}; file skipped"),
                ));
                continue;
            }
        };
        // Resolution order (I3): the declared frontmatter id, else the
        // shell-supplied ephemeral id. Sidecar adoption happens later, for
        // documents that declared none. A missing entry is a host bug.
        let (resolved_id, id_source) = match document.id {
            Some(id) => (Some(id), CharterIdSource::Document),
            None => (
                input.charter_ids.get(&relative).copied(),
                CharterIdSource::Ephemeral,
            ),
        };
        let Some(resolved_id) = resolved_id else {
            findings.push(Finding::violation(
                "charter-id-missing",
                &relative,
                "charter declares no id and the host supplied no ephemeral id; file skipped",
            ));
            continue;
        };
        let explicit = document.into_charter(resolved_id);
        let is_readme = relative.file_name().and_then(|name| name.to_str()) == Some("README.md");
        if is_readme || relative.components().count() == 1 {
            path_for_name
                .entry(name.clone())
                .or_insert(relative.clone());
        }
        let md_relative = relative.clone();
        charters
            .entry(name)
            .and_modify(|implicit| {
                implicit.id = explicit.id;
                implicit.id_source = id_source;
                implicit.title = explicit.title.clone();
                implicit.description = explicit.description.clone();
                if explicit.alias.is_some() {
                    implicit.alias = explicit.alias.clone();
                }
                if explicit.parent.is_some() {
                    implicit.parent = explicit.parent.clone();
                }
                if explicit.objectives.is_some() {
                    implicit.objectives = explicit.objectives.clone();
                }
                if explicit.state.is_some() {
                    implicit.state = explicit.state;
                }
                if explicit.base.is_some() {
                    implicit.base = explicit.base.clone();
                }
                if !explicit.predecessors.is_empty() {
                    implicit.predecessors = explicit.predecessors.clone();
                }
                implicit.md_file = Some(md_relative.clone());
            })
            .or_insert_with(|| {
                let mut charter = MarkdownCharter::from(explicit);
                charter.id_source = id_source;
                charter.md_file = Some(md_relative);
                charter
            });
    }

    // Exactly one root: materialize it when the workspace has no root files
    // yet, so flat charters always resolve to a parent.
    charters
        .entry(input.root_charter.clone())
        .or_insert_with(|| MarkdownCharter::from(implicit_charter(root_charter)));
    // A root without a README has no document to declare a state, so it
    // stays `New` like any other undeclared charter (implicit_charter leaves
    // `state: None`, and `effective_state()` defaults that to `New`).
    // Engagement requires every ancestor to be `Active`, so nothing beneath
    // an unactivated root is admitted until the root is explicitly activated.

    for charter in charters.values_mut() {
        if charter.id_source == CharterIdSource::Document {
            continue;
        }
        let Some(actions_file) = &charter.actions_file else {
            continue;
        };
        let path = Path::new("charters").join(sidecar_path(actions_file));
        if let Ok(path) = workspace_path(&path)
            && let Some(id) = sidecars
                .get(&path)
                .and_then(|meta| meta.charter.as_ref())
                .and_then(|charter| charter.id)
        {
            charter.id = id;
            charter.id_source = CharterIdSource::Sidecar;
        }
    }

    // A document that declares no `id` has no authoritative identity: loading
    // minted an ephemeral one (Concept Identity — an id is never recomputed
    // from mutable content), or adopted a persisted sidecar id if there was
    // one. Either way the document is the specified anchor, so the gap is
    // reported. The root README is excluded here because `doctor`'s
    // root-identity check already owns that case, with repair-aware wording.
    //
    // A charter with no `.md` at all — implicit, known only through its
    // `.actions` file — is the same gap with no document yet to point at
    // (specifications/workspace.md, "Materialize implicit charters when they
    // need an id"): `normalize file` now creates that `.md` on request, so
    // naming its would-be path here is a real, working fix rather than a
    // silent skip.
    for (name, charter) in &charters {
        if name == root_charter || charter.id_source == CharterIdSource::Document {
            continue;
        }
        let subject = charter.alias.as_deref().unwrap_or(&charter.title);
        let id = charter.id;
        let identity_gap = match charter.id_source {
            CharterIdSource::Sidecar => {
                format!("its sidecar records {id}, which belongs in the document frontmatter")
            }
            _ => "it loads with an ephemeral identity that changes on every load".to_string(),
        };
        match (&charter.md_file, &charter.actions_file) {
            (Some(path), _) => {
                findings.push(Finding::warning(
                    "charter-document-without-id",
                    path,
                    format!(
                        "charter '{subject}' declares no id, so {identity_gap}; run `clearhead normalize file <charter.md> --write` to stamp one"
                    ),
                ));
            }
            (None, Some(actions_file)) => {
                let Some(md_path) = document_anchor_for_actions(actions_file) else {
                    continue;
                };
                findings.push(Finding::warning(
                    "charter-document-without-id",
                    &md_path,
                    format!(
                        "charter '{subject}' has no document, so {identity_gap}; run `clearhead normalize file <charter.md> --write` to create it with a durable id"
                    ),
                ));
            }
            (None, None) => {}
        }
    }

    let name_to_alias: HashMap<String, String> = charters
        .iter()
        .filter_map(|(name, charter)| {
            charter
                .alias
                .as_ref()
                .map(|alias| (name.clone(), alias.clone()))
        })
        .collect();
    for (name, parent_name) in parent_hints(&path_for_name, root_charter) {
        if explicit_parent_charters.contains(&name) {
            continue;
        }
        let parent_alias = name_to_alias
            .get(&parent_name)
            .cloned()
            .unwrap_or(parent_name);
        if let Some(charter) = charters.get_mut(&name)
            && charter.parent.is_none()
        {
            charter.parent = Some(parent_alias);
        }
    }

    let known_aliases: HashSet<&str> = charters
        .values()
        .filter_map(|charter| charter.alias.as_deref())
        .collect();
    for (name, charter) in &charters {
        if let Some(parent) = &charter.parent
            && !known_aliases.contains(parent.as_str())
        {
            findings.push(Finding::warning(
                "unresolvable-parent",
                path_for_name
                    .get(name)
                    .cloned()
                    .unwrap_or_else(|| PathBuf::from("<unknown>")),
                format!(
                    "charter '{}' has unresolvable parent '{}' — use the alias (machine key), not the display title",
                    charter.alias.as_deref().unwrap_or(&charter.title),
                    parent
                ),
            ));
        }
    }

    for charter in charters.values_mut() {
        charter.plans_dir = (charter.id_source == CharterIdSource::Document)
            .then(|| charter_collection(&charter.id));
    }
    attach_plans(input, &mut charters, &mut findings)?;
    let mut charters: Vec<_> = charters.into_values().collect();
    let scope = PredecessorScope::new(&charters);
    for charter in &charters {
        if let Some(path) = &charter.actions_file {
            for diagnostic in scope.lint_active(&charter.actions) {
                findings.push(finding_from_lint_diagnostic(path, diagnostic));
            }
        }
        if let Some(path) = &charter.habits_file {
            let actions: Vec<_> = charter
                .habits
                .iter()
                .flat_map(|habit| std::iter::once(&habit.definition).chain(&habit.children))
                .cloned()
                .collect();
            for diagnostic in scope.lint_local(&actions, Some(charter.id), |id| {
                charter.habit_sources.get(&id).map(Into::into)
            }) {
                findings.push(finding_from_lint_diagnostic(path, diagnostic));
            }
        }
    }
    for (path, doc) in template_documents {
        for diagnostic in scope.lint_document(&doc) {
            findings.push(finding_from_lint_diagnostic(path, diagnostic));
        }
    }
    resolve_predecessors(&scope, &mut charters, &mut findings);
    let (objectives, objective_files): (Vec<_>, HashMap<_, _>) =
        assemble_objectives(input, &mut findings)
            .into_iter()
            .map(|(objective, path)| {
                let id = objective.id;
                (objective, (id, path))
            })
            .unzip();
    for charter in &charters {
        for reference in charter.objectives.iter().flatten() {
            if Objective::resolve_reference(reference, &objectives).is_none() {
                findings.push(Finding::warning(
                    "unresolvable-objective",
                    charter.md_file.clone().unwrap_or_else(|| PathBuf::from("<unknown>")),
                    format!(
                        "charter '{}' names objective '{reference}', which does not uniquely resolve to an alias or id in objectives/",
                        charter.alias.as_deref().unwrap_or(&charter.title)
                    ),
                ));
            }
        }
    }
    Ok(WorkspaceRead {
        sidecars,
        charters,
        objectives,
        objective_files,
        findings,
    })
}

/// Parse every objective under `objectives/`. A file that fails to parse,
/// including one with no id, is a finding and is skipped. Finding paths keep
/// the `objectives/` prefix so they cannot be mistaken for charter files.
fn assemble_objectives(
    input: &WorkspaceAssemblyInput,
    findings: &mut Vec<Finding>,
) -> Vec<(Objective, PathBuf)> {
    let paths = input
        .workspace_files()
        .filter(|path| {
            path.as_str()
                .strip_prefix("objectives/")
                .is_some_and(|relative| {
                    relative.ends_with(".md") && !has_hidden_component(relative)
                })
        })
        .map(|path| PathBuf::from(path.as_str()))
        .collect::<Vec<_>>();
    // An alias-less root objective takes the workspace's name.
    let workspace_name = input
        .workspace_text(Path::new("workspace.json"))
        .ok()
        .flatten()
        .and_then(|text| crate::workspace::parse_workspace_manifest(text).ok())
        .and_then(|manifest| manifest.workspace_name);
    let mut objectives = Vec::new();
    for path in paths {
        let content = match input.workspace_text(&path) {
            Ok(Some(content)) => content,
            Ok(None) => continue,
            Err(error) => {
                findings.push(Finding::violation(
                    "unreadable-file",
                    &path,
                    format!("could not decode file as UTF-8: {error}; file skipped"),
                ));
                continue;
            }
        };
        let relative = path
            .to_str()
            .and_then(|path| path.strip_prefix("objectives/"))
            .unwrap_or_default();
        let file_name = match relative {
            "README.md" => workspace_name.as_deref(),
            relative => objective_file_name(relative),
        };
        match parse_objective(content, file_name) {
            Ok(objective) => objectives.push((objective, path.clone())),
            Err(error) => findings.push(Finding::violation(
                "unparseable-file",
                &path,
                format!("could not load objective: {error}; file skipped"),
            )),
        }
    }
    objectives
}

/// Lower a pure assembled read to the domain model.
pub fn assembled_domain_model(read: WorkspaceRead) -> DomainModel {
    DomainModel {
        objectives: read.objectives,
        charters: read.charters.into_iter().map(Charter::from).collect(),
    }
}

/// The one finding for a quarantined action file. An unresolved merge
/// conflict is reported as E010 naming each conflict's lines; any other
/// integrity issue as `syntax-errors`.
fn quarantine_finding(path: &Path, issues: &[LintDiagnostic]) -> Finding {
    let conflicts: Vec<String> = issues
        .iter()
        .filter(|issue| issue.code == "E010")
        .map(|issue| format!("{}-{}", issue.range.start_row + 1, issue.range.end_row + 1))
        .collect();
    if !conflicts.is_empty() {
        let message = format!(
            "unresolved merge conflict at lines {}; file quarantined until resolved",
            conflicts.join(", ")
        );
        return Finding::violation("E010", path, message);
    }
    let summary = issues
        .first()
        .map(|first| {
            format!(
                "{} parser issue(s); first at line {}, column {}: {}; file quarantined",
                issues.len(),
                first.range.start_row + 1,
                first.range.start_col + 1,
                first.message
            )
        })
        .unwrap_or_else(|| "parser integrity issue; file quarantined".to_string());
    Finding::violation("syntax-errors", path, summary)
}

fn finding_from_lint_diagnostic(path: &Path, diagnostic: LintDiagnostic) -> Finding {
    match diagnostic.severity {
        LintSeverity::Error => Finding::violation_with_range(
            &diagnostic.code,
            path,
            diagnostic.message,
            diagnostic.range,
        ),
        LintSeverity::Warning | LintSeverity::Info => Finding::warning_with_range(
            &diagnostic.code,
            path,
            diagnostic.message,
            diagnostic.range,
        ),
    }
}

fn action_files(input: &WorkspaceAssemblyInput) -> Vec<PathBuf> {
    let mut paths = input
        .workspace_files()
        .filter(|path| {
            crate::workspace::action_files::is_charter_action_file(Path::new(path.as_str()))
        })
        .filter_map(|path| path.as_str().strip_prefix("charters/"))
        .filter(|path| !has_hidden_component(path))
        .map(PathBuf::from)
        .collect::<Vec<_>>();
    paths.sort();
    paths
}

fn charter_files(input: &WorkspaceAssemblyInput) -> Vec<PathBuf> {
    let mut paths = input
        .workspace_files()
        .filter_map(|path| path.as_str().strip_prefix("charters/"))
        .filter(|path| !has_hidden_component(path))
        .filter(|path| path.ends_with(".md"))
        .map(PathBuf::from)
        .collect::<Vec<_>>();
    paths.sort();
    paths
}

/// Parse every sidecar the read plan read (`charters/`, and `archive/` when the
/// scope asked for it) once, keyed by workspace path. One
/// that is not UTF-8 or not a valid sidecar is a `sidecar-corrupt` finding and
/// is skipped.
fn parse_sidecars(
    input: &WorkspaceAssemblyInput,
    findings: &mut Vec<Finding>,
) -> BTreeMap<WorkspacePath, CharterMetadata> {
    let mut sidecars = BTreeMap::new();
    for path in input
        .workspace_files()
        .filter(|path| is_sidecar(path.as_str()))
    {
        let Some(resource) = input.reads.workspace.snapshot.resource(path) else {
            continue;
        };
        let parsed = std::str::from_utf8(resource.bytes())
            .map_err(|error| error.to_string())
            .and_then(|source| parse_sidecar(source).map_err(|error| error.to_string()));
        match parsed {
            Ok(metadata) => {
                sidecars.insert(path.clone(), metadata);
            }
            Err(error) => findings.push(Finding::violation(
                "sidecar-corrupt",
                path.as_str()
                    .strip_prefix("charters/")
                    .unwrap_or(path.as_str()),
                format!("could not parse sidecar: {error}; its metadata and notes are skipped"),
            )),
        }
    }
    sidecars
}

fn is_sidecar(path: &str) -> bool {
    let hidden_json = |name: &str| name.starts_with('.') && name.ends_with(".json");
    if let Some(name) = path.strip_prefix("archive/") {
        return !name.contains('/') && hidden_json(name);
    }
    path.starts_with("charters/")
        && !has_hidden_parent_component(path)
        && path.rsplit('/').next().is_some_and(hidden_json)
}

/// Action metadata across sidecars; the first sidecar to set a field wins.
fn union_action_meta<'a>(
    sidecars: impl IntoIterator<Item = &'a CharterMetadata>,
) -> BTreeMap<String, ActionMeta> {
    let mut union: BTreeMap<String, ActionMeta> = BTreeMap::new();
    for (key, action) in sidecars.into_iter().flat_map(|metadata| &metadata.actions) {
        let target = union.entry(key.clone()).or_default();
        target.created = target.created.or(action.created);
        target.plan = target.plan.clone().or_else(|| action.plan.clone());
        target.occurrence = target
            .occurrence
            .clone()
            .or_else(|| action.occurrence.clone());
    }
    union
}

/// A collection is named by its charter's declared id (workspace.md, Plans), so
/// one made before that rule sits at an old name until it is moved by hand.
const UNOWNED_COLLECTION: &str = "calendar collection has no owning charter; resources are quarantined. If it belongs to a charter, move it to plans/<that charter's id>/; otherwise `clearhead doctor --fix` can remove the local collection, which may propagate deletion through vdirsyncer";

fn attach_plans(
    input: &WorkspaceAssemblyInput,
    charters: &mut BTreeMap<String, MarkdownCharter>,
    findings: &mut Vec<Finding>,
) -> Result<(), WorkspaceError> {
    let (inventory, mount) = input.effective_plan_inventory();
    let prefix = if mount == MountId::Workspace {
        Some("plans/")
    } else {
        None
    };
    let owned: HashSet<PathBuf> = charters
        .values()
        .filter_map(|charter| charter.plans_dir.clone())
        .collect();
    let mut reported = HashSet::new();
    for collection in &inventory.collections {
        let relative = match prefix {
            Some(prefix) => match collection.as_str().strip_prefix(prefix) {
                Some(relative) => relative,
                None => continue,
            },
            None => collection.as_str(),
        };
        if relative.is_empty() || relative.contains('/') || relative.starts_with('.') {
            continue;
        }
        let relative = PathBuf::from(relative);
        if !owned.contains(&relative) && reported.insert(relative.clone()) {
            findings.push(Finding::violation_at(
                mount,
                "unowned-plans-collection",
                relative,
                UNOWNED_COLLECTION,
            ));
        }
    }

    for logical in inventory
        .files
        .paths()
        .filter(|path| path.as_str().ends_with(".ics"))
        .filter(|path| !has_hidden_component(path.as_str()))
    {
        let relative_str = match prefix {
            Some(prefix) => match logical.as_str().strip_prefix(prefix) {
                Some(path) => path,
                None => continue,
            },
            None => logical.as_str(),
        };
        let relative = PathBuf::from(relative_str);
        let Some(collection) = relative.parent() else {
            continue;
        };
        let Some(charter) = charters
            .values_mut()
            .find(|charter| charter.plans_dir.as_deref() == Some(collection))
        else {
            let collection = collection.to_path_buf();
            if reported.insert(collection.clone()) {
                findings.push(Finding::violation_at(
                    mount,
                    "unowned-plans-collection",
                    collection,
                    UNOWNED_COLLECTION,
                ));
            }
            continue;
        };
        let source = match input.plan_text(logical) {
            Ok(Some(source)) => source,
            Ok(None) => continue,
            Err(error) => {
                findings.push(Finding::violation_at(
                    mount,
                    "unreadable-file",
                    &relative,
                    format!("could not decode ics as UTF-8: {error}; file skipped"),
                ));
                continue;
            }
        };
        match parse_ics(source, &relative) {
            Ok(plans) => {
                // Parses, but an event lacks what sync needs: sync holds it
                // (ics_schedule_spec.md, VEVENT-only integration).
                if let Some(reason) = crate::workspace::calendar::unreadable_reason(source) {
                    findings.push(Finding::violation_at(
                        mount,
                        "held-calendar-file",
                        &relative,
                        format!(
                            "{reason}; sync holds this file and reads no event as deleted until it reads cleanly or is removed"
                        ),
                    ));
                }
                charter.plans.extend(plans);
            }
            Err(error) => findings.push(Finding::violation_at(
                mount,
                "unparseable-file",
                &relative,
                format!("could not parse ics: {error}; file skipped"),
            )),
        }
    }
    Ok(())
}

fn read_failure_findings(input: &WorkspaceAssemblyInput) -> Vec<Finding> {
    let workspace = input.reads.workspace.failures.iter().map(|failure| {
        Finding::violation_at(
            MountId::Workspace,
            "unreadable-file",
            PathBuf::from(failure.path.as_str()),
            format!("could not read file: {}; file skipped", failure.message),
        )
    });
    let external = input
        .reads
        .external_plans
        .iter()
        .flat_map(|read| &read.failures)
        .map(|failure| {
            Finding::violation_at(
                MountId::ExternalPlans,
                "unreadable-file",
                PathBuf::from(failure.path.as_str()),
                format!("could not read file: {}; file skipped", failure.message),
            )
        });
    workspace.chain(external).collect()
}

fn has_hidden_component(path: &str) -> bool {
    path.split('/').any(|component| component.starts_with('.'))
}

fn has_hidden_parent_component(path: &str) -> bool {
    path.rsplit_once('/')
        .is_some_and(|(parent, _)| has_hidden_component(parent))
}

fn workspace_path(path: &Path) -> Result<WorkspacePath, String> {
    WorkspacePath::new(path.to_string_lossy().replace('\\', "/")).map_err(|error| error.to_string())
}

fn parent_hints(
    path_for_name: &HashMap<String, PathBuf>,
    root_charter: &str,
) -> Vec<(String, String)> {
    path_for_name
        .iter()
        .filter_map(|(name, path)| {
            infer_parent_charter_name_for_workspace(path, root_charter)
                .map(|parent| (name.clone(), parent))
        })
        .collect()
}

/// Resolve each predecessor that is not already a full UUID to the one action
/// or charter it names (action_file_format.md, Predecessors): full UUID, then
/// short UUID, then alias, with `a:` or `c:` choosing the kind. A reference
/// that matches more than one at its strongest tier stays unresolved (W009).
fn resolve_predecessors(
    scope: &PredecessorScope,
    charters: &mut [MarkdownCharter],
    findings: &mut Vec<Finding>,
) {
    for charter in charters {
        let actions_file = charter.actions_file.clone().unwrap_or_default();
        for sourced in &mut charter.actions {
            let waiter = format!("action '{}'", sourced.action.name);
            for predecessor in sourced.action.predecessors.iter_mut().flatten() {
                resolve_predecessor(scope, predecessor, &waiter, &actions_file, findings);
            }
        }
        // A base wait resolves as `<` does (charters.md), reported at the document.
        let waiter = format!(
            "charter '{}' base",
            charter.alias.as_deref().unwrap_or(&charter.title)
        );
        let md_file = charter.md_file.clone().unwrap_or_default();
        for predecessor in charter
            .base
            .iter_mut()
            .flat_map(|base| &mut base.predecessors)
            .chain(&mut charter.predecessors)
        {
            resolve_predecessor(scope, predecessor, &waiter, &md_file, findings);
        }
    }
}

fn resolve_predecessor(
    scope: &PredecessorScope,
    predecessor: &mut PredecessorRef,
    waiter: &str,
    path: &Path,
    findings: &mut Vec<Finding>,
) {
    if predecessor.resolved_uuid.is_some() {
        return;
    }
    match scope.resolve(&predecessor.raw_ref) {
        Ok(ReferenceTarget::Action(id) | ReferenceTarget::Charter(id)) => {
            predecessor.resolved_uuid = Some(id);
        }
        Err(error) if error.is_ambiguous() => findings.push(Finding::warning(
            "ambiguous-predecessor",
            path,
            format!(
                "{waiter} waits on '{}', which names more than one action or charter, so it waits on nothing; use c:, a:, a path, or a UUID",
                predecessor.raw_ref
            ),
        )),
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::workspace::actions::SourceRange;
    use crate::workspace::resource::{
        ResourceRevision, ResourceSnapshot, WorkspaceInventory, WorkspaceSnapshot,
    };

    fn input(
        root_charter: &str,
        workspace: &[(&str, &str)],
        external: Option<&[(&str, &str)]>,
        external_collections: &[&str],
    ) -> WorkspaceAssemblyInput {
        fn mount(
            files: &[(&str, &str)],
            collections: &[&str],
        ) -> (MountInventory, MountReadEvidence) {
            let snapshots = files
                .iter()
                .map(|(path, bytes)| {
                    ResourceSnapshot::new(
                        WorkspacePath::new(*path).unwrap(),
                        bytes.as_bytes().to_vec(),
                        ResourceRevision::new(format!("{path}-rev")),
                    )
                })
                .collect::<Vec<_>>();
            let inventory = MountInventory {
                files: WorkspaceInventory::new(
                    snapshots
                        .iter()
                        .map(|snapshot| (snapshot.path().clone(), snapshot.revision().clone())),
                ),
                collections: collections
                    .iter()
                    .map(|path| WorkspacePath::new(*path).unwrap())
                    .collect(),
            };
            let reads = MountReadEvidence {
                snapshot: WorkspaceSnapshot::new(snapshots).unwrap(),
                failures: vec![],
            };
            (inventory, reads)
        }

        let (workspace_inventory, workspace_reads) = mount(workspace, &[]);
        let (external_inventory, external_reads) = external
            .map(|files| mount(files, external_collections))
            .unzip();
        let charter_ids: HashMap<PathBuf, Uuid> = workspace
            .iter()
            .filter_map(|(path, _)| path.strip_prefix("charters/"))
            .filter(|path| path.ends_with(".md") && !path.split('/').any(|c| c.starts_with('.')))
            .map(|path| (PathBuf::from(path), Uuid::now_v7()))
            .collect();
        WorkspaceAssemblyInput {
            root_charter: root_charter.into(),
            inventory: WorkspaceMounts {
                workspace: workspace_inventory,
                external_plans: external_inventory,
            },
            reads: WorkspaceMounts {
                workspace: workspace_reads,
                external_plans: external_reads,
            },
            charter_ids,
            now: "2026-11-01T00:00:00Z".parse().unwrap(),
        }
    }

    #[test]
    fn lint_finding_conversion_preserves_severity_and_source_range() {
        let range = SourceRange {
            start_row: 3,
            start_col: 4,
            end_row: 3,
            end_col: 8,
        };
        let error = finding_from_lint_diagnostic(
            Path::new("template"),
            LintDiagnostic::error("E002", "invalid template".into(), range),
        );
        assert_eq!(
            error.severity,
            super::super::findings::FindingSeverity::Violation
        );
        assert_eq!(error.range, Some(range));

        let warning = finding_from_lint_diagnostic(
            Path::new("template"),
            LintDiagnostic::warning("habit-id-missing", "persist id".into(), range),
        );
        assert_eq!(
            warning.severity,
            super::super::findings::FindingSeverity::Warning
        );
        assert_eq!(warning.range, Some(range));
    }

    #[test]
    fn project_scope_names_the_primary_charter_without_a_host_path() {
        let id = Uuid::now_v7();
        let read = assemble_workspace(&input(
            "platform",
            &[("charters/next.actions", &format!("[ ] Pure assembly #{id}"))],
            None,
            &[],
        ))
        .unwrap();
        assert_eq!(read.charters[0].alias.as_deref(), Some("platform"));
        assert_eq!(read.charters[0].actions[0].action.id, id);
    }

    #[test]
    fn legacy_named_project_root_does_not_parent_itself() {
        let id = Uuid::now_v7();
        let Ok(read) = assemble_workspace(&input(
            "platform",
            &[(
                "charters/platform.actions",
                &format!("[ ] Legacy root #{id}"),
            )],
            None,
            &[],
        )) else {
            panic!("legacy project root should assemble");
        };
        let Some(root) = read.charters.first() else {
            panic!("project root Charter should exist");
        };

        assert_eq!(root.alias.as_deref(), Some("platform"));
        assert_eq!(root.parent, None);
    }

    #[test]
    fn external_empty_collection_is_not_flattened_into_workspace_plans() {
        let read = assemble_workspace(&input(
            "workspace",
            &[("charters/inbox.actions", "[ ] Inbox")],
            Some(&[]),
            &["orphan"],
        ))
        .unwrap();
        let finding = read
            .findings
            .iter()
            .find(|finding| finding.code == "unowned-plans-collection")
            .unwrap();
        assert_eq!(finding.mount, MountId::ExternalPlans);
        assert_eq!(finding.path, PathBuf::from("orphan"));
    }

    #[test]
    fn durable_sidecar_plan_link_hydrates_domain_relation() {
        let id = Uuid::now_v7();
        let uid = "calendar-owned@example.com";
        let sidecar = format!(r#"{{"actions":{{"{id}":{{"plan":{{"uid":"{uid}"}}}}}}}}"#);
        let read = assemble_workspace(&input(
            "workspace",
            &[
                ("charters/work.actions", &format!("[ ] Linked #{id}")),
                ("charters/.work.json", &sidecar),
            ],
            None,
            &[],
        ))
        .unwrap();

        let work = read
            .charters
            .iter()
            .find(|charter| charter.alias.as_deref() == Some("work"))
            .unwrap();
        assert_eq!(
            work.actions[0].action.plan_id,
            Some(crate::workspace::calendar::ics::plan_id_from_ics_uid(uid))
        );
    }

    #[test]
    fn recovered_action_source_is_explicitly_quarantined() {
        let read = assemble_workspace(&input(
            "workspace",
            &[("charters/work.actions", "[ ] Broken [ note")],
            None,
            &[],
        ))
        .unwrap();
        assert!(
            read.charters
                .iter()
                .all(|charter| charter.actions.is_empty())
        );
        assert!(
            read.findings
                .iter()
                .any(|finding| finding.code == "syntax-errors")
        );
    }

    #[test]
    fn flat_charters_descend_from_one_root_even_without_root_files() {
        let read = assemble_workspace(&input(
            "personal",
            &[("charters/health.actions", "[ ] Walk")],
            None,
            &[],
        ))
        .unwrap();

        let roots: Vec<_> = read
            .charters
            .iter()
            .filter(|charter| charter.parent.is_none())
            .collect();
        assert_eq!(roots.len(), 1);
        assert_eq!(roots[0].alias.as_deref(), Some("personal"));
        // No README declares its id, so it owns no calendar collection.
        assert_eq!(roots[0].plans_dir, None);
        assert_eq!(roots[0].state, None);
        let health = read
            .charters
            .iter()
            .find(|charter| charter.alias.as_deref() == Some("health"))
            .unwrap();
        assert_eq!(health.parent.as_deref(), Some("personal"));
    }

    #[test]
    fn root_readme_without_state_is_not_promoted_to_active() {
        let read = assemble_workspace(&input(
            "personal",
            &[(
                "charters/README.md",
                "---\nalias: personal\n---\n# Personal\n",
            )],
            None,
            &[],
        ))
        .unwrap();

        let root = read
            .charters
            .iter()
            .find(|charter| charter.parent.is_none())
            .unwrap();
        assert_eq!(root.state, None);
    }

    #[test]
    fn charters_load_in_a_stable_order() {
        let files: Vec<(String, String)> = [
            "kale", "apple", "zebra", "mango", "fig", "pear", "lime", "date",
        ]
        .iter()
        .map(|name| {
            (
                format!("charters/{name}.actions"),
                format!("[ ] {name} work\n"),
            )
        })
        .collect();
        let files: Vec<(&str, &str)> = files
            .iter()
            .map(|(p, c)| (p.as_str(), c.as_str()))
            .collect();
        let order = || {
            assemble_workspace(&input("home", &files, None, &[]))
                .unwrap()
                .charters
                .into_iter()
                .map(|charter| charter.title)
                .collect::<Vec<_>>()
        };
        let first = order();
        assert_eq!(first, order(), "two loads, one order");
        let mut sorted = first.clone();
        sorted.sort();
        assert_eq!(first, sorted, "charters come back sorted by name");
    }

    #[test]
    fn objectives_are_assembled_and_an_id_less_one_is_a_finding() {
        let read = assemble_workspace(&input(
            "home",
            &[
                (
                    "charters/README.md",
                    "---\nalias: home\nobjectives: [eat-well]\n---\n# Home\n",
                ),
                (
                    "objectives/eat-well.md",
                    "---\nid: 01a0fb10-0000-7000-8000-0000000000b0\n---\n# Eat well\n",
                ),
                ("objectives/no-id.md", "# Daydream\n"),
                ("objectives/.hidden/skipped.md", "not an objective"),
            ],
            None,
            &[],
        ))
        .unwrap();

        assert_eq!(read.objectives.len(), 1);
        assert_eq!(read.objectives[0].alias.as_deref(), Some("eat-well"));
        let finding = read
            .findings
            .iter()
            .find(|finding| finding.path == Path::new("objectives/no-id.md"))
            .expect("an id-less objective is reported");
        assert!(finding.message.contains("no id"), "{}", finding.message);
        assert!(
            !read
                .findings
                .iter()
                .any(|f| f.code == "unresolvable-objective"),
            "eat-well resolves by its file stem"
        );
        let model = assembled_domain_model(read);
        let root = model.charters.iter().find(|c| c.is_root()).unwrap();
        assert_eq!(
            model.objectives_of(root)[0].alias.as_deref(),
            Some("eat-well")
        );
    }

    #[test]
    fn an_alias_less_root_objective_takes_the_workspace_name() {
        let read = assemble_workspace(&input(
            "home",
            &[
                ("workspace.json", r#"{"workspace_name":"household"}"#),
                (
                    "charters/README.md",
                    "---\nalias: home\nobjectives: [household]\n---\n# Home\n",
                ),
                (
                    "objectives/README.md",
                    "---\nid: 01a0fb10-0000-7000-8000-0000000000b0\n---\n",
                ),
            ],
            None,
            &[],
        ))
        .unwrap();

        assert_eq!(read.objectives[0].alias.as_deref(), Some("household"));
        assert!(
            !read
                .findings
                .iter()
                .any(|f| f.code == "unresolvable-objective")
        );
    }

    #[test]
    fn a_charter_naming_an_ambiguous_objective_is_a_finding() {
        for reference in ["#0195", "duplicate"] {
            let content = format!("---\nalias: home\nobjectives: ['{reference}']\n---\n# Home\n");
            let read = assemble_workspace(&input(
                "home",
                &[
                    ("charters/README.md", &content),
                    ("objectives/one.md", "---\nid: 01951111-0000-7000-8000-000000000001\nalias: duplicate\n---\n# One\n"),
                    ("objectives/two.md", "---\nid: 01952222-0000-7000-8000-000000000002\nalias: duplicate\n---\n# Two\n"),
                ],
                None,
                &[],
            )).unwrap();
            let finding = read
                .findings
                .iter()
                .find(|f| f.code == "unresolvable-objective")
                .expect("ambiguous objective reported");
            assert!(finding.message.contains(reference));
            let model = assembled_domain_model(read);
            assert!(model.objectives_of(&model.charters[0]).is_empty());
        }
    }

    #[test]
    fn a_charter_naming_a_missing_objective_is_a_finding() {
        let read = assemble_workspace(&input(
            "home",
            &[(
                "charters/README.md",
                "---\nalias: home\nobjectives: [Eat well]\n---\n# Home\n",
            )],
            None,
            &[],
        ))
        .unwrap();
        let finding = read
            .findings
            .iter()
            .find(|f| f.code == "unresolvable-objective")
            .expect("unknown objective reported");
        assert!(
            finding.message.contains("'Eat well'"),
            "{}",
            finding.message
        );
    }

    #[test]
    fn a_predecessor_resolves_to_an_action_or_a_charter() {
        let charter = "01a0fb10-0000-7000-8000-0000000000c1";
        let action = "02a0fb10-0000-7000-8000-000000000001";
        let read = assemble_workspace(&input(
            "home",
            &[
                (
                    "charters/groceries.md",
                    &format!("---\nid: {charter}\nalias: groceries\n---\n# Groceries\n"),
                ),
                (
                    "charters/next.actions",
                    &format!(
                        "[ ] Shop =groceries #{action}\n\
                         [ ] Shared alias <groceries\n\
                         [ ] Charter prefix <c:groceries\n\
                         [ ] Action prefix <a:groceries\n\
                         [ ] Short uuid <#01a0fb10\n"
                    ),
                ),
            ],
            None,
            &[],
        ))
        .unwrap();
        let resolved = |name: &str| {
            read.charters
                .iter()
                .flat_map(|charter| &charter.actions)
                .find(|sourced| sourced.action.name == name)
                .unwrap()
                .action
                .depends_on()
        };
        let charter = Uuid::parse_str(charter).unwrap();
        assert_eq!(
            resolved("Shared alias"),
            Vec::<Uuid>::new(),
            "an action and a charter share it"
        );
        assert_eq!(resolved("Charter prefix"), vec![charter]);
        assert_eq!(
            resolved("Action prefix"),
            vec![Uuid::parse_str(action).unwrap()]
        );
        assert_eq!(resolved("Short uuid"), vec![charter]);
        assert!(
            read.findings
                .iter()
                .any(|finding| finding.code == "ambiguous-predecessor"
                    && finding.message.contains("Shared alias")),
            "an ambiguous wait is reported: {:?}",
            read.findings
        );
    }

    #[test]
    fn a_type_prefix_chooses_between_an_action_and_a_charter() {
        let mut charter = MarkdownCharter::from(implicit_charter("groceries"));
        let action = Uuid::now_v7();
        charter.actions.push(SourcedAction {
            action: crate::domain::Action {
                id: action,
                alias: Some("groceries".into()),
                ..Default::default()
            },
            source_metadata: None,
        });
        let id = charter.id;
        let scope = PredecessorScope::new(&[charter]);
        assert!(scope.resolve("groceries").unwrap_err().is_ambiguous());
        assert_eq!(
            scope.resolve("c:groceries").unwrap(),
            ReferenceTarget::Charter(id)
        );
        assert_eq!(
            scope.resolve("a:groceries").unwrap(),
            ReferenceTarget::Action(action)
        );
    }
}
