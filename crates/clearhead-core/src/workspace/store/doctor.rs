//! Pure workspace diagnosis over host-supplied doctor evidence.
//!
//! Core decides what observations mean and which repairs are safe. Native file
//! discovery, byte reads, clocks, locking, and repair execution belong to the
//! workspace adapter.

use super::findings::{Finding, FindingSeverity};
use super::load::{WorkspaceRead, syntax_error_summary};
use super::pathing::{PRIMARY_ACTIONS_FILE, PRIMARY_DOCUMENT_FILE};
use crate::domain::{Action, ActionState, CharterState, PredecessorRef};
use crate::workspace::calendar::undecided::{CalendarUndecided, undecided_findings};
use crate::workspace::charter::{MarkdownCharter, charter_frontmatter_id, parse_charter};
use crate::workspace::completed_actions_path;
use crate::workspace::manifest::WorkspaceManifest;
use crate::workspace::resource::{ResourceLocation, ResourceRevision, WorkspacePath};
use crate::workspace::sidecar::{CharterMetadata, parse_sidecar, sidecar_path};
use chrono::{DateTime, Local};
use serde::Serialize;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::{Path, PathBuf};
use uuid::Uuid;

/// One host-observed text resource. Read failure is evidence, not an I/O error
/// leaked into Core.
#[derive(Clone, Debug)]
pub struct DoctorDocument {
    pub path: WorkspacePath,
    pub bytes: Result<Vec<u8>, String>,
    pub revision: ResourceRevision,
}

/// One sidecar and whether its path-derived companion action file exists.
#[derive(Clone, Debug)]
pub struct DoctorSidecarEvidence {
    pub document: DoctorDocument,
    pub companion_exists: bool,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DurabilityResidueKind {
    PendingJournal,
    OrphanedTemp,
}

#[derive(Clone, Debug)]
pub struct DurabilityResidue {
    pub location: ResourceLocation,
    pub kind: DurabilityResidueKind,
}

/// Opaque revision evidence for one observed calendar collection.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DoctorCollectionEvidence {
    pub location: ResourceLocation,
    pub revision: ResourceRevision,
    /// Contents of the collection's vdir `displayname` file, when present.
    pub displayname: Option<String>,
}

/// Host-neutral observations required by doctor beyond normal workspace
/// assembly.
#[derive(Clone, Debug)]
pub struct DoctorEvidence {
    pub manifest: WorkspaceManifest,
    pub completed_actions: Vec<DoctorDocument>,
    pub archived_actions: Vec<DoctorDocument>,
    /// Archived charter documents, searched for references to a replaced id.
    pub archived_charters: Vec<DoctorDocument>,
    /// The root charter's `charters/README.md`, when present.
    pub root_readme: Option<DoctorDocument>,
    pub sidecars: Vec<DoctorSidecarEvidence>,
    /// Archive-root-relative sidecars, used only as note relocation destinations.
    pub archived_sidecars: Vec<DoctorSidecarEvidence>,
    pub plan_collections: Vec<DoctorCollectionEvidence>,
    pub durability_residue: Vec<DurabilityResidue>,
    /// What this machine's last calendar sync left undecided, when anything.
    pub calendar_undecided: Option<CalendarUndecided>,
    pub observed_at: DateTime<Local>,
}

/// A repair Core has proven safe from the supplied evidence. Adapters execute
/// these typed instructions; shells never scrape human finding messages.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum DoctorRepair {
    /// Move a complete log, never discard it. Destination is written first.
    RelocateNotes {
        source: WorkspacePath,
        destination: WorkspacePath,
        id: String,
        expected: ResourceRevision,
        destination_expected: Option<ResourceRevision>,
    },
    PruneSidecarEntry {
        path: WorkspacePath,
        id: String,
        expected: ResourceRevision,
    },
    RemoveSidecar {
        path: WorkspacePath,
        expected: ResourceRevision,
    },
    RemovePlansCollection {
        location: ResourceLocation,
        expected: ResourceRevision,
    },
    /// Name a calendar collection after its charter's alias. The name is
    /// derived from the charter document, so rewriting it is always safe.
    WriteCollectionDisplayname {
        location: ResourceLocation,
        name: String,
        expected: ResourceRevision,
    },
    /// Rewrite the root sidecar's charter id to mirror the README's.
    MirrorRootCharterId {
        path: WorkspacePath,
        id: Uuid,
        expected: ResourceRevision,
    },
}

/// Everything a doctor run concluded. Nothing was changed to produce it.
#[derive(Debug, Serialize)]
pub struct Diagnosis {
    /// All findings, most severe first, then by path.
    pub findings: Vec<Finding>,
    pub checked_charters: usize,
    /// Open actions plus actions in completed archives.
    pub checked_actions: usize,
    /// Typed, host-neutral repairs omitted from the stable JSON report.
    #[serde(skip)]
    pub repairs: Vec<DoctorRepair>,
}

impl Diagnosis {
    pub fn violations(&self) -> usize {
        self.count(FindingSeverity::Violation)
    }

    pub fn warnings(&self) -> usize {
        self.count(FindingSeverity::Warning)
    }

    fn count(&self, severity: FindingSeverity) -> usize {
        self.findings
            .iter()
            .filter(|f| f.severity == severity)
            .count()
    }
}

/// Run every coherence check over a workspace read and immutable native
/// observations. This function performs no I/O and is suitable for any host.
pub fn diagnose(read: &WorkspaceRead, evidence: &DoctorEvidence) -> Diagnosis {
    let mut findings = read.findings.clone();
    let mut repairs = Vec::new();

    check_workspace_identity(&evidence.manifest, &mut findings);
    let completed = collect_completed_actions(&evidence.completed_actions, &mut findings);
    let (archived, archived_owners) =
        collect_archived_action_states(&evidence.archived_actions, &mut findings);
    let charters = &read.charters;

    check_duplicate_uuids(charters, &completed, &mut findings);
    let archived_charters = collect_archived_charter_ids(&evidence.archived_charters);
    check_dangling_predecessors(
        charters,
        &completed,
        &archived,
        &archived_charters,
        &mut findings,
    );
    check_charter_alias_collisions(charters, &mut findings);
    check_charters_name_objectives(charters, &mut findings);
    check_open_actions_under_unresolved_parents(charters, &mut findings);
    findings.extend(state_coherence_findings(charters));
    let known_action_ids = collect_known_action_ids(charters, &completed);
    let has_quarantined_source = findings.iter().any(|f| f.code == "syntax-errors");
    check_root_identity(
        read,
        evidence,
        !has_quarantined_source,
        &mut findings,
        &mut repairs,
    );
    if !has_quarantined_source {
        check_sidecar_coherence(
            &evidence.sidecars,
            &known_action_ids,
            &mut findings,
            &mut repairs,
        );
        let owners = note_destinations(evidence, charters, &completed, archived_owners);
        check_notes(evidence, owners, &mut findings, &mut repairs);
        check_orphaned_sidecars(
            &evidence.sidecars,
            &known_action_ids,
            &mut findings,
            &mut repairs,
        );
    }
    check_collection_displaynames(
        charters,
        &evidence.plan_collections,
        &mut findings,
        &mut repairs,
    );
    check_sidecar_created_sanity(&evidence.sidecars, evidence.observed_at, &mut findings);
    check_durability_residue(&evidence.durability_residue, &mut findings);
    if let Some(undecided) = &evidence.calendar_undecided {
        findings.extend(undecided_findings(undecided, charters));
    }

    repairs.extend(findings.iter().filter_map(|finding| {
        if finding.code != "unowned-plans-collection" {
            return None;
        }
        let path = WorkspacePath::new(path_text(&finding.path)).ok()?;
        let location = ResourceLocation::new(finding.mount, path);
        evidence
            .plan_collections
            .iter()
            .find(|collection| collection.location == location)
            .map(|collection| DoctorRepair::RemovePlansCollection {
                location,
                expected: collection.revision.clone(),
            })
    }));

    findings.sort_by(|a, b| {
        b.severity
            .cmp(&a.severity)
            .then_with(|| a.mount.cmp(&b.mount))
            .then_with(|| a.path.cmp(&b.path))
            .then_with(|| a.code.cmp(&b.code))
    });

    let open_actions: usize = charters.iter().map(|c| c.actions.len()).sum();
    let completed_actions: usize = completed.values().map(Vec::len).sum();
    Diagnosis {
        findings,
        checked_charters: charters.len(),
        checked_actions: open_actions + completed_actions,
        repairs,
    }
}

/// Diagnose lifecycle contradictions that require the complete Charter graph.
///
/// This is separate from file lint so doctor and long-lived clients such as the
/// LSP consume one rule over the same assembled workspace state.
pub fn state_coherence_findings(charters: &[MarkdownCharter]) -> Vec<Finding> {
    let mut findings = Vec::new();

    for charter in charters {
        let ancestors = charter_ancestors(charter, charters);
        let local_state = charter.state.unwrap_or_default();

        if local_state == CharterState::New {
            let open_actions = charter
                .actions
                .iter()
                .filter(|sourced| {
                    !matches!(
                        sourced.action.state,
                        ActionState::Completed | ActionState::Cancelled
                    )
                })
                .count();
            if open_actions > 0 {
                let reference =
                    crate::workspace::charter_reference(charter.id, charter.alias.as_deref());
                findings.push(Finding::warning(
                    "new-charter-open-actions",
                    charter.actions_file.as_ref().or(charter.md_file.as_ref()).cloned().unwrap_or_else(|| PathBuf::from("<unknown>")),
                    format!(
                        "Charter '{}' is New with {open_actions} open action(s) hidden from engagement; run `clearhead update charter {reference} --state active` to admit them",
                        charter.title
                    ),
                ));
            }
        }

        if let Some((ancestor, state)) = ancestors.iter().find(|(_, state)| state.is_terminal()) {
            if !local_state.is_terminal() {
                findings.push(Finding::violation(
                    "open-charter-under-terminal-ancestor",
                    charter.actions_file.as_ref().or(charter.md_file.as_ref()).cloned().unwrap_or_else(|| PathBuf::from("<unknown>")),
                    format!(
                        "Charter '{}' is {} beneath terminal Charter '{}' ({state}); reconcile the descendant explicitly",
                        charter.title, local_state, ancestor.title
                    ),
                ));
            }
        } else if local_state == CharterState::Active
            && let Some((ancestor, state)) = ancestors
                .iter()
                .find(|(_, state)| matches!(state, CharterState::New | CharterState::Blocked))
        {
            findings.push(Finding::warning(
                "active-charter-under-inactive-ancestor",
                charter.actions_file.as_ref().or(charter.md_file.as_ref()).cloned().unwrap_or_else(|| PathBuf::from("<unknown>")),
                format!(
                    "Active Charter '{}' is beneath Charter '{}' ({state}); its work stream is not admitted",
                    charter.title, ancestor.title
                ),
            ));
        }

        let scope = std::iter::once((charter, local_state))
            .chain(ancestors.iter().copied())
            .collect::<Vec<_>>();
        let terminal = scope.iter().find(|(_, state)| state.is_terminal());
        let inactive = scope
            .iter()
            .find(|(_, state)| matches!(state, CharterState::New | CharterState::Blocked));
        let action_path = charter
            .actions_file
            .clone()
            .unwrap_or_else(|| PathBuf::from("<unknown>"));

        for sourced in &charter.actions {
            let action = &sourced.action;
            let is_open = !matches!(
                action.state,
                ActionState::Completed | ActionState::Cancelled
            );
            if is_open && let Some((ancestor, state)) = terminal {
                findings.push(Finding::violation(
                    "open-action-under-terminal-charter",
                    action_path.clone(),
                    format!(
                        "Open Action '{}' is beneath terminal Charter '{}' ({state}); reconcile the Action explicitly",
                        action.name, ancestor.title
                    ),
                ));
            } else if action.state == ActionState::InProgress
                && let Some((ancestor, state)) = inactive
            {
                findings.push(Finding::warning(
                    "in-progress-action-under-inactive-charter",
                    action_path.clone(),
                    format!(
                        "InProgress Action '{}' is beneath Charter '{}' ({state}); the work stream is not admitted",
                        action.name, ancestor.title
                    ),
                ));
            }
        }
    }

    findings
}

fn charter_ancestors<'a>(
    charter: &'a MarkdownCharter,
    charters: &'a [MarkdownCharter],
) -> Vec<(&'a MarkdownCharter, CharterState)> {
    let mut ancestors = Vec::new();
    let mut visited = HashSet::from([charter.id]);
    let mut current = charter;

    while let Some(parent_ref) = current.parent.as_deref() {
        let Some(parent) = crate::reference::resolve_frontmatter_reference(charters, parent_ref)
        else {
            break;
        };
        if !visited.insert(parent.id) {
            break;
        }
        ancestors.push((parent, parent.state.unwrap_or_default()));
        current = parent;
    }

    ancestors
}

fn check_workspace_identity(manifest: &WorkspaceManifest, findings: &mut Vec<Finding>) {
    if manifest.workspace_id.is_none() {
        findings.push(Finding::warning(
            "uninitialized-workspace",
            "workspace.json",
            "workspace has no workspace_id — queries use an ephemeral identity that changes every session; run `clearhead init` to assign a durable one",
        ));
    }
}

/// Parse every `*.completed.actions` archive, keyed by charter-root-relative
/// path. Unparseable archives become findings, like the loader's own files.
fn collect_completed_actions(
    documents: &[DoctorDocument],
    findings: &mut Vec<Finding>,
) -> HashMap<PathBuf, Vec<Action>> {
    let mut completed = HashMap::new();
    for document in documents {
        let relative = logical_path_buf(&document.path);
        let source = match document_text(document) {
            Ok(source) => source,
            Err(error) => {
                findings.push(Finding::violation(
                    "unreadable-file",
                    &relative,
                    format!("could not read completed archive: {error}"),
                ));
                continue;
            }
        };
        match crate::workspace::parse_document(source) {
            Ok(doc) => {
                if !doc.syntax_errors.is_empty() {
                    findings.push(Finding::warning(
                        "syntax-errors",
                        &relative,
                        syntax_error_summary(&doc),
                    ));
                }
                completed.insert(relative, doc.actions);
            }
            Err(error) => findings.push(Finding::violation(
                "unparseable-file",
                &relative,
                format!("could not parse completed archive: {error}"),
            )),
        }
    }
    completed
}

/// A UUID appearing more than once across open files and completed archives —
/// copy-pasted lines, or a crash mid-archive leaving both copies.
fn check_duplicate_uuids(
    charters: &[MarkdownCharter],
    completed: &HashMap<PathBuf, Vec<Action>>,
    findings: &mut Vec<Finding>,
) {
    let mut seen: HashMap<Uuid, Vec<PathBuf>> = HashMap::new();
    for (file, action) in all_actions(charters, completed) {
        seen.entry(action.id).or_default().push(file.clone());
    }
    for charter in charters {
        if let Some(file) = &charter.habits_file {
            for habit in &charter.habits {
                for action in std::iter::once(&habit.definition).chain(habit.children.iter()) {
                    seen.entry(action.id).or_default().push(file.clone());
                }
            }
        }
    }
    for (id, files) in seen {
        if files.len() > 1 {
            let list: Vec<String> = files.iter().map(|f| f.display().to_string()).collect();
            findings.push(Finding::violation(
                "duplicate-uuid",
                &files[0],
                format!(
                    "uuid {} appears {} times: {}",
                    id,
                    files.len(),
                    list.join(", ")
                ),
            ));
        }
    }
}

/// The ids of archived charters, read from their frontmatter. A document
/// without a readable id is skipped here; other checks report it.
fn collect_archived_charter_ids(documents: &[DoctorDocument]) -> HashSet<Uuid> {
    documents
        .iter()
        .filter_map(|document| document_text(document).ok())
        .filter_map(|source| {
            crate::workspace::charter_frontmatter_id(source)
                .ok()
                .flatten()
        })
        .collect()
}

/// Index every archived action by UUID to its terminal state, reading the
/// `archive/` region as plaintext (no graph). This is what lets a predecessor
/// pointing into the archive resolve to a *state* — satisfied / abandoned —
/// rather than reading as a broken reference. Unparseable archives become
/// warnings, not violations: archived history is lower-stakes than live files.
fn collect_archived_action_states(
    documents: &[DoctorDocument],
    findings: &mut Vec<Finding>,
) -> (HashMap<Uuid, ActionState>, HashMap<String, PathBuf>) {
    let mut states = HashMap::new();
    let mut owners = HashMap::new();
    for document in documents {
        let relative = logical_path_buf(&document.path);
        let archived_path = Path::new("archive").join(&relative);
        let history = crate::workspace::action_files::is_action_history(&archived_path);
        let habits = matches!(
            crate::workspace::action_files::classify_action_file(&relative),
            Some((_, crate::workspace::action_files::ActionFileRole::Habits))
        );
        if !history && !habits {
            continue;
        }
        let source = match document_text(document) {
            Ok(source) => source,
            Err(error) => {
                findings.push(Finding::warning(
                    "unreadable-archive",
                    &relative,
                    format!("could not read archived actions file: {error}"),
                ));
                continue;
            }
        };
        match crate::workspace::parse_document(source) {
            Ok(doc) => {
                for action in doc.actions {
                    owners.insert(action.id.to_string(), sidecar_path(&archived_path));
                    if history {
                        states.insert(action.id, action.state);
                    }
                }
            }
            Err(error) => findings.push(Finding::warning(
                "unparseable-archive",
                &relative,
                format!("could not parse archived actions: {error}"),
            )),
        }
    }
    (states, owners)
}

/// A predecessor reference (`<uuid`) resolved against the live workspace and,
/// failing that, the archive. It names an action or a charter; a charter in
/// the archive is terminal, so a wait on it is satisfied. Only UUID-shaped references are judged; unresolved
/// name/alias text is the linter's live-buffer territory. An archived target
/// resolves three ways:
///
/// - **satisfied** — Completed: the dependency was met; not a finding.
/// - **abandoned** — Cancelled (or otherwise non-completed): you depend on
///   something that was dropped; a `warning`.
/// - **dangling** — resolves nowhere, live or archived: a genuine broken
///   reference; a `violation`.
fn check_dangling_predecessors(
    charters: &[MarkdownCharter],
    completed: &HashMap<PathBuf, Vec<Action>>,
    archived: &HashMap<Uuid, ActionState>,
    archived_charters: &HashSet<Uuid>,
    findings: &mut Vec<Finding>,
) {
    let known: HashSet<Uuid> = all_actions(charters, completed)
        .map(|(_, a)| a.id)
        .chain(charters.iter().map(|charter| charter.id))
        .chain(archived_charters.iter().copied())
        .collect();
    for (waiter, file, pred) in predecessor_refs(charters) {
        let target = pred
            .resolved_uuid
            .or_else(|| Uuid::parse_str(pred.raw_ref.trim()).ok());
        let Some(target) = target else { continue };
        if known.contains(&target) {
            continue; // live target — resolves normally
        }
        match archived.get(&target) {
            // satisfied — the dependency was completed before archival.
            Some(ActionState::Completed) => {}
            // abandoned — the dependency was cancelled/dropped.
            Some(_) => findings.push(Finding::warning(
                "abandoned-predecessor",
                file,
                format!(
                    "{waiter} depends on {target} which was archived without completing (abandoned)"
                ),
            )),
            // dangling — resolves nowhere, live or archived.
            None => findings.push(Finding::violation(
                "dangling-predecessor",
                file,
                format!(
                    "{waiter} depends on {target} which matches no action or charter, open, completed, or archived"
                ),
            )),
        }
    }
}

/// Every predecessor in the workspace with who waits and the file it is
/// written in: each action's `<`, and each charter's `base` predecessors.
fn predecessor_refs(
    charters: &[MarkdownCharter],
) -> impl Iterator<Item = (String, &PathBuf, &PredecessorRef)> {
    charters.iter().flat_map(|charter| {
        let actions = charter.actions_file.iter().flat_map(move |file| {
            charter.actions.iter().flat_map(move |sa| {
                let waiter = format!("action '{}'", sa.action.name);
                sa.action
                    .predecessors
                    .iter()
                    .flatten()
                    .map(move |pred| (waiter.clone(), file, pred))
            })
        });
        let base = charter.md_file.iter().flat_map(move |file| {
            let waiter = format!(
                "charter '{}' base",
                charter.alias.as_deref().unwrap_or(&charter.title)
            );
            charter
                .base
                .iter()
                .flat_map(|base| &base.predecessors)
                .map(move |pred| (waiter.clone(), file, pred))
        });
        actions.chain(base)
    })
}

/// Two charters claiming the same alias — resolution becomes last-writer-wins.
/// A plan without an objective is not yet a plan (platform Decision 43): report
/// every live charter that names none. Reported, never refused, and only by
/// doctor, so ordinary commands stay quiet. Closed and cancelled charters are
/// finished and need none.
fn check_charters_name_objectives(charters: &[MarkdownCharter], findings: &mut Vec<Finding>) {
    for charter in charters {
        if matches!(
            charter.state,
            Some(CharterState::Closed | CharterState::Cancelled)
        ) || charter
            .objectives
            .as_ref()
            .is_some_and(|objectives| !objectives.is_empty())
        {
            continue;
        }
        let path = charter
            .md_file
            .clone()
            .or_else(|| charter.actions_file.clone())
            .unwrap_or_else(|| PathBuf::from("<unknown>"));
        findings.push(Finding::warning(
            "charter-without-objective",
            path,
            format!(
                "charter '{}' names no objective; add `objectives: [<alias>]` naming a file in objectives/",
                charter.alias.as_deref().unwrap_or(&charter.title)
            ),
        ));
    }
}

fn check_charter_alias_collisions(charters: &[MarkdownCharter], findings: &mut Vec<Finding>) {
    let mut by_alias: HashMap<&str, Vec<&MarkdownCharter>> = HashMap::new();
    for charter in charters {
        if let Some(alias) = charter.alias.as_deref() {
            by_alias.entry(alias).or_default().push(charter);
        }
    }
    for (alias, group) in by_alias {
        if group.len() > 1 {
            let titles: Vec<&str> = group.iter().map(|c| c.title.as_str()).collect();
            findings.push(Finding::violation(
                "alias-collision",
                charter_file(group[0]),
                format!(
                    "alias '{}' is claimed by {} charters: {} — references resolve to an arbitrary one",
                    alias,
                    group.len(),
                    titles.join(", ")
                ),
            ));
        }
    }
}

/// Open actions under a charter whose parent cannot be resolved to any loaded
/// charter. The common real-world cause is a parent charter that was archived
/// while a child charter still has live work, so agenda views keep surfacing
/// that work under a now-missing branch.
fn check_open_actions_under_unresolved_parents(
    charters: &[MarkdownCharter],
    findings: &mut Vec<Finding>,
) {
    let known_aliases: HashSet<&str> = charters.iter().filter_map(|c| c.alias.as_deref()).collect();

    for charter in charters {
        let Some(parent) = charter.parent.as_deref() else {
            continue;
        };
        let nested_under_another_charter = charter
            .actions_file
            .as_ref()
            .map(|path| path.components().count() > 1)
            .unwrap_or(false);
        if !nested_under_another_charter || known_aliases.contains(parent) {
            continue;
        }

        let open_count = charter
            .actions
            .iter()
            .filter(|sa| {
                !matches!(
                    sa.action.state,
                    ActionState::Completed | ActionState::Cancelled
                )
            })
            .count();
        if open_count == 0 {
            continue;
        }

        findings.push(Finding::warning(
            "archived-parent-open-actions",
            charter_file(charter),
            format!(
                "charter '{}' has {} open action(s) but its parent '{}' is not loaded; this usually means the parent charter was archived or deleted while child work remains open",
                charter.alias.as_deref().unwrap_or(&charter.title),
                open_count,
                parent,
            ),
        ));
    }
}

/// Sidecar entries whose UUID matches no action in the charter file or its
/// completed archive — stale metadata with no owner.
fn collect_known_action_ids(
    charters: &[MarkdownCharter],
    completed: &HashMap<PathBuf, Vec<Action>>,
) -> HashSet<Uuid> {
    let mut known = HashSet::new();
    for charter in charters {
        for habit in &charter.habits {
            known.insert(habit.definition.id);
            known.extend(habit.children.iter().map(|child| child.id));
        }
        for sa in &charter.actions {
            known.insert(sa.action.id);
            known.extend(sa.action.plan_id);
        }
    }
    for actions in completed.values() {
        for action in actions {
            known.insert(action.id);
            known.extend(action.plan_id);
        }
    }
    known
}

fn check_sidecar_coherence(
    sidecars: &[DoctorSidecarEvidence],
    known_action_ids: &HashSet<Uuid>,
    findings: &mut Vec<Finding>,
    repairs: &mut Vec<DoctorRepair>,
) {
    for sidecar in sidecars {
        let Some(metadata) = parsed_sidecar(sidecar) else {
            continue;
        };
        let relative = logical_path_buf(&sidecar.document.path);
        for key in metadata.actions.keys() {
            let orphaned = Uuid::parse_str(key)
                .map(|id| !known_action_ids.contains(&id))
                .unwrap_or(true);
            if orphaned {
                let companion = companion_actions_path(&sidecar.document.path);
                findings.push(Finding::warning(
                    "sidecar-orphan",
                    &relative,
                    format!(
                        "entry '{}' matches no action in {} or its completed archive",
                        key, companion
                    ),
                ));
                repairs.push(DoctorRepair::PruneSidecarEntry {
                    path: sidecar.document.path.clone(),
                    id: key.clone(),
                    expected: sidecar.document.revision.clone(),
                });
            }
        }
    }
}

/// The sidecar each entity's notes belong in, keyed by entity id and
/// workspace-relative (`charters/…` or `archive/…`). This is the rule
/// `doctor` checks notes against, shared so a writer puts a note where
/// `doctor` expects it.
pub fn note_sidecars(read: &WorkspaceRead, evidence: &DoctorEvidence) -> HashMap<String, PathBuf> {
    let mut ignored = Vec::new();
    let completed = collect_completed_actions(&evidence.completed_actions, &mut ignored);
    let (_, archived_owners) =
        collect_archived_action_states(&evidence.archived_actions, &mut ignored);
    note_destinations(evidence, &read.charters, &completed, archived_owners)
}

fn note_destinations(
    evidence: &DoctorEvidence,
    charters: &[MarkdownCharter],
    completed: &HashMap<PathBuf, Vec<Action>>,
    mut owners: HashMap<String, PathBuf>,
) -> HashMap<String, PathBuf> {
    for document in &evidence.archived_charters {
        if let Ok(source) = document_text(document)
            && let Ok(Some(id)) = crate::workspace::charter_frontmatter_id(source)
            && let Some(anchor) =
                super::actions_anchor_for_document(Path::new(document.path.as_str()))
        {
            owners.insert(
                id.to_string(),
                Path::new("archive").join(sidecar_path(&anchor)),
            );
        }
    }
    for (path, action) in all_actions(charters, completed) {
        owners.insert(
            action.id.to_string(),
            Path::new("charters").join(sidecar_path(path)),
        );
    }
    for charter in charters {
        let anchor = charter.actions_file.clone().or_else(|| {
            charter
                .md_file
                .as_ref()
                .and_then(|path| super::actions_anchor_for_document(path))
        });
        if let Some(anchor) = anchor {
            let path = Path::new("charters").join(sidecar_path(&anchor));
            owners.insert(charter.id.to_string(), path.clone());
            for habit in &charter.habits {
                for action in std::iter::once(&habit.definition).chain(habit.children.iter()) {
                    owners.insert(action.id.to_string(), path.clone());
                }
            }
        }
    }
    owners
}

/// Notes follow entity identity, unlike prunable orphan action metadata.
fn check_notes(
    evidence: &DoctorEvidence,
    owners: HashMap<String, PathBuf>,
    findings: &mut Vec<Finding>,
    repairs: &mut Vec<DoctorRepair>,
) {
    let sidecars = evidence
        .sidecars
        .iter()
        .map(|sidecar| ("charters", sidecar))
        .chain(
            evidence
                .archived_sidecars
                .iter()
                .map(|sidecar| ("archive", sidecar)),
        )
        .map(|(region, sidecar)| {
            (
                WorkspacePath::new(format!("{region}/{}", sidecar.document.path)).unwrap(),
                (sidecar, parsed_sidecar(sidecar)),
            )
        })
        .collect::<std::collections::BTreeMap<_, _>>();
    for (source, (sidecar, metadata)) in &sidecars {
        let Some(metadata) = metadata else {
            continue;
        };
        for id in metadata.notes.keys() {
            let relative = logical_path_buf(source);
            let Some(destination) = owners.get(id) else {
                findings.push(Finding::warning(
                    "orphaned-notes",
                    &relative,
                    format!("notes for '{id}' match no known entity; retained, never pruned"),
                ));
                continue;
            };
            if *destination == relative {
                continue;
            }
            let Ok(destination) =
                WorkspacePath::new(destination.to_string_lossy().replace('\\', "/"))
            else {
                continue;
            };
            findings.push(Finding::warning(
                "misplaced-notes",
                &relative,
                format!("notes for '{id}' belong in {destination}; doctor --fix relocates them"),
            ));
            let destination_sidecar = sidecars.get(&destination);
            let destination_expected =
                destination_sidecar.map(|(s, _)| s.document.revision.clone());
            // Never replace unreadable destination data with an empty sidecar.
            if destination_sidecar.is_some_and(|(_, metadata)| metadata.is_none()) {
                continue;
            }
            repairs.push(DoctorRepair::RelocateNotes {
                source: source.clone(),
                destination,
                id: id.clone(),
                expected: sidecar.document.revision.clone(),
                destination_expected,
            });
        }
    }
}

/// The earliest plausible `created` timestamp. ClearHead's files-as-truth
/// storage did not exist before this, so anything earlier is a corrupt
/// derivation (a non-v7 id whose random bits decoded as a timestamp), not
/// real history.
const EARLIEST_PLAUSIBLE_CREATED: &str = "2020-01-01T00:00:00Z";

/// Sidecar `created` timestamps outside a sane window — after now, or before
/// ClearHead could have created anything.
///
/// The classic failure is a non-v7 id decoded as if its high bits were a v7
/// timestamp: 12 such entries in the 5081–10143 range were found on
/// 2026-07-10, live in the RDF graph where recency queries surfaced them
/// first. The schema types `created` as a string and lint's W005 future check
/// runs pre-hydration on the DSL, so neither observes the sidecar value —
/// this is the only place the invariant actually runs.
fn check_sidecar_created_sanity(
    sidecars: &[DoctorSidecarEvidence],
    observed_at: DateTime<Local>,
    findings: &mut Vec<Finding>,
) {
    let floor = DateTime::parse_from_rfc3339(EARLIEST_PLAUSIBLE_CREATED)
        .expect("EARLIEST_PLAUSIBLE_CREATED is a valid RFC3339 constant")
        .with_timezone(&Local);
    for sidecar in sidecars {
        let Some(metadata) = parsed_sidecar(sidecar) else {
            continue;
        };
        let relative = logical_path_buf(&sidecar.document.path);
        for (key, action) in &metadata.actions {
            let Some(created) = action.created else {
                continue;
            };
            if created > observed_at || created < floor {
                findings.push(Finding::warning(
                    "implausible-created",
                    &relative,
                    format!(
                        "entry '{}' has created '{}', outside the plausible window (after now, or before {})",
                        key,
                        created.to_rfc3339(),
                        EARLIEST_PLAUSIBLE_CREATED,
                    ),
                ));
            }
        }
    }
}

/// A charter's calendar collection whose `displayname` is missing or no longer
/// its alias: the charter document committed, but refreshing this derived
/// name did not (or never ran). Charters without an alias are skipped, as in
/// the writer, since the folder name is then the only name available.
fn check_collection_displaynames(
    charters: &[MarkdownCharter],
    collections: &[DoctorCollectionEvidence],
    findings: &mut Vec<Finding>,
    repairs: &mut Vec<DoctorRepair>,
) {
    for charter in charters {
        let (Some(alias), Some(plans_dir)) =
            (charter.alias.as_deref(), charter.plans_dir.as_deref())
        else {
            continue;
        };
        let Some(collection) = collections
            .iter()
            .find(|collection| Path::new(collection.location.path.as_str()) == plans_dir)
        else {
            continue;
        };
        if collection.displayname.as_deref() == Some(alias) {
            continue;
        }
        let current = match &collection.displayname {
            Some(name) => format!("is named '{name}'"),
            None => "has no display name".to_string(),
        };
        findings.push(Finding::warning_at(
            collection.location.mount,
            "stale-collection-displayname",
            plans_dir,
            format!(
                "calendar collection {current}, but its charter's alias is '{alias}'; `clearhead doctor --fix` renames it"
            ),
        ));
        repairs.push(DoctorRepair::WriteCollectionDisplayname {
            location: collection.location.clone(),
            name: alias.to_string(),
            expected: collection.revision.clone(),
        });
    }
}

/// A `.<stem>.json` sidecar whose `<stem>.actions` file is gone entirely.
fn check_orphaned_sidecars(
    sidecars: &[DoctorSidecarEvidence],
    known_action_ids: &HashSet<Uuid>,
    findings: &mut Vec<Finding>,
    repairs: &mut Vec<DoctorRepair>,
) {
    for sidecar in sidecars.iter().filter(|sidecar| !sidecar.companion_exists) {
        let retains_live_metadata = parsed_sidecar(sidecar).is_none_or(|metadata| {
            !metadata.notes.is_empty()
                || !metadata.extra.is_empty()
                || metadata.actions.keys().any(|key| {
                    Uuid::parse_str(key)
                        .ok()
                        .is_some_and(|id| known_action_ids.contains(&id))
                })
        });
        if retains_live_metadata {
            continue;
        }
        let relative = logical_path_buf(&sidecar.document.path);
        findings.push(Finding::warning(
            "orphaned-sidecar",
            &relative,
            format!(
                "sidecar has no matching {} file",
                companion_actions_path(&sidecar.document.path)
            ),
        ));
        repairs.push(DoctorRepair::RemoveSidecar {
            path: sidecar.document.path.clone(),
            expected: sidecar.document.revision.clone(),
        });
    }
}

/// Crash residue: a `.pending` journal (reported, never replayed — that is
/// loading's job) and orphaned `.tmp.*` staging files nothing ever sweeps.
fn check_durability_residue(residue: &[DurabilityResidue], findings: &mut Vec<Finding>) {
    for item in residue {
        let (code, message) = match item.kind {
            DurabilityResidueKind::PendingJournal => (
                "pending-journal",
                "interrupted write batch; the next loading command will replay it (doctor does not)",
            ),
            DurabilityResidueKind::OrphanedTemp => (
                "orphaned-temp",
                "staging file from an interrupted write; safe to delete once no clearhead process is running",
            ),
        };
        findings.push(Finding::warning_at(
            item.location.mount,
            code,
            logical_path_buf(&item.location.path),
            message,
        ));
    }
}

/// Every action with the file it lives in: open actions from loaded charters,
/// closed ones from their completed archives.
/// Legacy user-layout root document that now loads as a separate charter.
const LEGACY_ROOT_DOCUMENT: &str = "next.md";

/// The root charter's identity lives in `charters/README.md` frontmatter and its
/// sidecar mirrors it (specifications/workspace.md, The Root Charter). Only a
/// conflict whose replaced id nothing references is repaired; every other gap
/// is reported, because roots are never merged silently.
fn check_root_identity(
    read: &WorkspaceRead,
    evidence: &DoctorEvidence,
    can_repair: bool,
    findings: &mut Vec<Finding>,
    repairs: &mut Vec<DoctorRepair>,
) {
    let readme = evidence
        .root_readme
        .as_ref()
        .and_then(|document| document_text(document).ok());
    let readme_alias = readme
        .and_then(|text| parse_charter(text).ok())
        .and_then(|charter| charter.alias);
    if readme_alias.is_none() && evidence.manifest.workspace_name.is_none() {
        findings.push(Finding::warning(
            "unnamed-root-charter",
            PRIMARY_DOCUMENT_FILE,
            "the root charter has no README alias and the workspace has no persisted workspace_name, so it loads under a fallback name; run `clearhead init` to persist one",
        ));
    }
    if read
        .charters
        .iter()
        .any(|charter| charter.md_file.as_deref() == Some(Path::new(LEGACY_ROOT_DOCUMENT)))
    {
        findings.push(Finding::warning(
            "legacy-root-document",
            LEGACY_ROOT_DOCUMENT,
            "next.md loads as a separate charter named `next`; the root's prose belongs in README.md, so merge it there by hand and delete next.md",
        ));
    }

    // A flat completed-history file named after the root's own alias or the
    // project directory predates the fix to `charter_stem`, which used to
    // derive the root's completed-history name that way instead of the
    // reserved `next` stem. No other charter can share the root's alias, so
    // this can only be root history; like `next.md`, it is real content and
    // is reported for a human merge, never auto-fixed.
    let reserved_completed = completed_actions_path(Path::new(PRIMARY_ACTIONS_FILE));
    let legacy_names: BTreeSet<String> = readme_alias
        .into_iter()
        .chain(evidence.manifest.workspace_name.clone())
        .map(|candidate| format!("{candidate}.completed.actions"))
        .collect();
    for document in &evidence.completed_actions {
        let path = logical_path_buf(&document.path);
        if path == reserved_completed {
            continue;
        }
        let is_flat = path
            .parent()
            .map(|parent| parent.as_os_str().is_empty())
            .unwrap_or(true);
        if is_flat
            && let Some(filename) = path.file_name().and_then(|s| s.to_str())
            && legacy_names.contains(filename)
        {
            findings.push(Finding::warning(
                "legacy-root-completed-history",
                &path,
                format!(
                    "{} predates the reserved next.completed.actions stem; merge its entries there by hand and delete it",
                    path.display()
                ),
            ));
        }
    }

    let Some(readme) = readme else {
        return;
    };
    let root_sidecar = sidecar_path(Path::new(PRIMARY_ACTIONS_FILE));
    let sidecar = evidence
        .sidecars
        .iter()
        .find(|sidecar| logical_path_buf(&sidecar.document.path) == root_sidecar);
    let sidecar_id = sidecar
        .and_then(parsed_sidecar)
        .and_then(|metadata| metadata.charter)
        .and_then(|charter| charter.id);

    match charter_frontmatter_id(readme) {
        Err(_) => {}
        Ok(None) => findings.push(Finding::warning(
            "root-readme-without-id",
            PRIMARY_DOCUMENT_FILE,
            match sidecar_id {
                Some(id) => format!(
                    "README.md declares no id, so the root's identity is derived on every load; its sidecar records {id}, which belongs in the README frontmatter; run `clearhead normalize file <path-to-README.md> --write`"
                ),
                None => {
                    "README.md declares no id, so the root's identity is derived on every load; run `clearhead normalize file <path-to-README.md> --write`"
                        .to_string()
                }
            },
        )),
        Ok(Some(readme_id)) => {
            let (Some(sidecar), Some(sidecar_id)) = (sidecar, sidecar_id) else {
                return;
            };
            if sidecar_id == readme_id {
                return;
            }
            let path = logical_path_buf(&sidecar.document.path);
            let references = id_references(sidecar_id, read, evidence, &sidecar.document.path);
            if references.is_empty() && can_repair {
                findings.push(Finding::warning(
                    "root-identity-conflict",
                    &path,
                    format!(
                        "root sidecar records {sidecar_id} but README.md declares {readme_id}; nothing references {sidecar_id}, so `doctor --fix` mirrors the README id"
                    ),
                ));
                repairs.push(DoctorRepair::MirrorRootCharterId {
                    path: sidecar.document.path.clone(),
                    id: readme_id,
                    expected: sidecar.document.revision.clone(),
                });
            } else {
                let referenced_by = if references.is_empty() {
                    "a quarantined source may reference it".to_string()
                } else {
                    format!("it is referenced by {}", references.join(", "))
                };
                findings.push(Finding::violation(
                    "root-identity-conflict",
                    &path,
                    format!(
                        "root sidecar records {sidecar_id} but README.md declares {readme_id}; {referenced_by}, so reconcile by hand"
                    ),
                ));
            }
        }
    }
}

/// Workspace files that mention `id`, other than the root sidecar recording it.
fn id_references(
    id: Uuid,
    read: &WorkspaceRead,
    evidence: &DoctorEvidence,
    root_sidecar: &WorkspacePath,
) -> Vec<String> {
    let needle = id.to_string();
    let mut places = BTreeSet::new();
    for charter in &read.charters {
        let mentions_charter =
            charter.id == id || charter.parent.as_deref() == Some(needle.as_str());
        let mentions_action = charter.actions.iter().any(|sourced| {
            sourced.action.charter.as_deref() == Some(needle.as_str())
                || sourced
                    .action
                    .predecessors
                    .iter()
                    .flatten()
                    .any(|predecessor| predecessor.raw_ref.contains(&needle))
        });
        if mentions_charter || mentions_action {
            places.insert(path_text(&charter_file(charter)));
        }
    }
    let live = evidence.completed_actions.iter().chain(
        evidence
            .sidecars
            .iter()
            .map(|sidecar| &sidecar.document)
            .filter(|document| &document.path != root_sidecar),
    );
    for document in live {
        if document_text(document).is_ok_and(|text| text.contains(&needle)) {
            places.insert(document.path.to_string());
        }
    }
    for document in evidence
        .archived_actions
        .iter()
        .chain(&evidence.archived_charters)
    {
        if document_text(document).is_ok_and(|text| text.contains(&needle)) {
            places.insert(format!("archive/{}", document.path));
        }
    }
    places.into_iter().collect()
}

fn all_actions<'a>(
    charters: &'a [MarkdownCharter],
    completed: &'a HashMap<PathBuf, Vec<Action>>,
) -> impl Iterator<Item = (&'a PathBuf, &'a Action)> {
    let open = charters
        .iter()
        .filter_map(|c| c.actions_file.as_ref().map(|f| (f, c)))
        .flat_map(|(file, charter)| charter.actions.iter().map(move |sa| (file, &sa.action)));
    let closed = completed
        .iter()
        .flat_map(|(file, actions)| actions.iter().map(move |a| (file, a)));
    open.chain(closed)
}

fn charter_file(charter: &MarkdownCharter) -> PathBuf {
    charter
        .actions_file
        .clone()
        .or_else(|| charter.md_file.clone())
        .unwrap_or_else(|| PathBuf::from(&charter.title))
}

fn parsed_sidecar(evidence: &DoctorSidecarEvidence) -> Option<CharterMetadata> {
    document_text(&evidence.document)
        .ok()
        .and_then(|source| parse_sidecar(source).ok())
}

fn document_text(document: &DoctorDocument) -> Result<&str, String> {
    let bytes = document.bytes.as_ref().map_err(Clone::clone)?;
    std::str::from_utf8(bytes).map_err(|error| error.to_string())
}

fn companion_actions_path(path: &WorkspacePath) -> String {
    let (parent, filename) = path
        .as_str()
        .rsplit_once('/')
        .map_or(("", path.as_str()), |(parent, filename)| (parent, filename));
    let stem = filename
        .strip_prefix('.')
        .and_then(|name| name.strip_suffix(".json"))
        .unwrap_or(filename);
    if parent.is_empty() {
        format!("{stem}.actions")
    } else {
        format!("{parent}/{stem}.actions")
    }
}

fn logical_path_buf(path: &WorkspacePath) -> PathBuf {
    PathBuf::from(path.as_str())
}

fn path_text(path: &Path) -> String {
    path.to_string_lossy().into_owned()
}
