use clap::{Args, Parser, Subcommand, ValueEnum};
use std::path::PathBuf;
use std::sync::LazyLock;

/// CLI argument parser - returns typed structs for ergonomic access
pub fn parse_cli() -> Cli {
    Cli::parse()
}

/// How every reference argument is read (specifications/reference_syntax.md).
const REFERENCE_HELP: &str = "\
References: '#<uuid>' or '#<prefix>' (4+ hex digits) and urn:uuid:<full uuid> name a UUID; \
a bare argument is an alias or alias path, even when it is all hex. Quote the # form, \
since # starts a shell comment: clearhead show action '#01951111'. Scripts should prefer \
urn:uuid:<uuid>, which needs no quotes. Matching titles or names is a search, not a reference.";

/// CLI-specific table column filtering options (for use with clap arg parsing)
#[derive(Args, Clone, Default, Debug, PartialEq)]
pub struct CliTableOptions {
    /// Only show these columns (comma-separated: name,state,priority)
    #[arg(long, value_delimiter = ',')]
    pub columns: Option<Vec<String>>,

    /// Hide these columns (comma-separated)
    #[arg(long, value_delimiter = ',')]
    pub hide_columns: Option<Vec<String>>,

    /// List all available column names and descriptions
    #[arg(long)]
    pub list_columns: bool,
}

/// Editable fields shared by `add plan` and `update plan` commands.
#[derive(Args, Clone, Default, Debug)]
pub struct PlanFields {
    /// Priority (1-9)
    #[arg(short, long)]
    pub priority: Option<u32>,

    /// Contexts (can be specified multiple times)
    #[arg(short, long)]
    pub context: Vec<String>,

    /// Description
    #[arg(short, long)]
    pub description: Option<String>,

    /// Alias for referencing this plan
    #[arg(short, long)]
    pub alias: Option<String>,

    /// State — plans do not have state; use `update action --state` for actions
    #[arg(short, long, value_enum)]
    pub state: Option<ActionStateArg>,
}

/// Schedule fields used by plan commands. Plans live in `.ics` files and
/// describe when actions should be generated.
#[derive(Args, Clone, Default, Debug)]
pub struct PlanScheduleFields {
    /// Schedule anchor datetime (RFC3339, e.g. 2026-04-28T10:00:00-07:00)
    #[arg(long)]
    pub scheduled_at: Option<String>,

    /// RFC5545 recurrence rule, e.g. FREQ=WEEKLY;BYDAY=MO
    #[arg(long)]
    pub rrule: Option<String>,

    /// Template name to bind through recurring VTODO DESCRIPTION
    #[arg(long)]
    pub template: Option<String>,
}

/// Charter state values for CLI
#[derive(Clone, Copy, ValueEnum, Debug)]
pub enum CharterStateArg {
    /// Not yet active (default when omitted)
    New,
    /// Actively being worked on
    Active,
    /// Blocked on an external dependency
    Blocked,
    /// All work done; ready to archive
    Closed,
    /// Abandoned without completion; ready to archive
    Cancelled,
}

impl From<CharterStateArg> for clearhead_core::CharterState {
    fn from(s: CharterStateArg) -> Self {
        match s {
            CharterStateArg::New => clearhead_core::CharterState::New,
            CharterStateArg::Active => clearhead_core::CharterState::Active,
            CharterStateArg::Blocked => clearhead_core::CharterState::Blocked,
            CharterStateArg::Closed => clearhead_core::CharterState::Closed,
            CharterStateArg::Cancelled => clearhead_core::CharterState::Cancelled,
        }
    }
}

/// Action state values for CLI
#[derive(Clone, Copy, ValueEnum, Debug)]
pub enum ActionStateArg {
    /// Not started (default)
    NotStarted,
    /// In progress
    InProgress,
    /// Blocked/waiting
    Blocked,
    /// Completed
    Completed,
    /// Cancelled
    Cancelled,
}

impl From<ActionStateArg> for clearhead_core::ActionState {
    fn from(s: ActionStateArg) -> Self {
        match s {
            ActionStateArg::NotStarted => clearhead_core::ActionState::NotStarted,
            ActionStateArg::InProgress => clearhead_core::ActionState::InProgress,
            ActionStateArg::Blocked => clearhead_core::ActionState::BlockedOrAwaiting,
            ActionStateArg::Completed => clearhead_core::ActionState::Completed,
            ActionStateArg::Cancelled => clearhead_core::ActionState::Cancelled,
        }
    }
}

/// `clearhead --version`: this build, the specification release it implements
/// and the grammar release it parses with. Editors compare the grammar against
/// their own parser to detect drift.
static VERSION: LazyLock<String> = LazyLock::new(|| {
    let grammar = clearhead_core::grammar_version()
        .map(|v| format!(", grammar {v}"))
        .unwrap_or_default();
    format!(
        "{} (specification {}{grammar})",
        env!("CARGO_PKG_VERSION"),
        clearhead_core::SPECIFICATION
    )
});

#[derive(Parser)]
#[command(
    name = "clearhead",
    version = VERSION.as_str(),
    about,
    long_about = None,
    after_help = REFERENCE_HELP
)]
pub struct Cli {
    /// Sets a custom config file
    #[arg(short, long, value_name = "FILE")]
    pub config: Option<PathBuf>,

    /// Turn debugging information on
    #[arg(short, long, action = clap::ArgAction::Count)]
    pub debug: u8,

    /// Restrict commands to a specific workspace by name (e.g. clearhead-cli)
    #[arg(long, global = true)]
    pub workspace: Option<String>,

    #[command(subcommand)]
    pub command: Verb,
}

#[derive(Subcommand)]
pub enum Verb {
    /// Read and list items (plans, actions, charters)
    Read {
        #[command(subcommand)]
        target: ReadTarget,
    },

    /// Show details of a single item
    Show {
        #[command(subcommand)]
        target: ShowTarget,
    },

    /// Add a new item
    Add {
        #[command(subcommand)]
        target: AddTarget,
    },

    /// Update an existing item
    Update {
        #[command(subcommand)]
        target: UpdateTarget,
    },

    /// Mark an item as completed
    Complete {
        #[command(subcommand)]
        target: CompleteTarget,
    },

    /// Delete an item
    Delete {
        #[command(subcommand)]
        target: DeleteTarget,
    },

    /// Apply an ordered batch of action operations atomically
    Transact {
        /// JSON request file; reads stdin when omitted
        file: Option<PathBuf>,
        /// Validate and report the result without writing anything
        #[arg(long)]
        dry_run: bool,
    },

    /// Query the workspace graph with in-process SPARQL over Core's dataset
    Query {
        #[command(subcommand)]
        target: QueryTarget,
    },

    /// Format a file
    Format {
        #[command(subcommand)]
        target: FormatTarget,
    },

    /// Lint a file for errors and warnings
    Lint {
        #[command(subcommand)]
        target: LintTarget,
    },

    /// Normalize a file (ensure UUIDs, format)
    Normalize {
        #[command(subcommand)]
        target: NormalizeTarget,
    },

    /// Merge three .actions files by UUID, writing the result to OURS
    MergeActions {
        base: PathBuf,
        ours: PathBuf,
        theirs: PathBuf,
    },

    /// Apply changes from a patch file
    Patch {
        #[command(subcommand)]
        target: PatchTarget,
    },

    /// Archive completed items
    Archive {
        #[command(subcommand)]
        target: ArchiveTarget,
    },

    /// Export items to external formats
    Export {
        #[command(subcommand)]
        target: ExportTarget,
    },

    /// Import external formats into canonical workspace storage
    Import {
        #[command(subcommand)]
        target: ImportTarget,
    },

    /// Cancel an item (sets state to Cancelled without deleting)
    Cancel {
        #[command(subcommand)]
        target: CancelTarget,
    },

    /// Reopen a closed action in place (use unarchive for stored history)
    Reopen {
        #[command(subcommand)]
        target: ReopenTarget,
    },

    /// Move an archived root tree back to the active file
    Unarchive {
        #[command(subcommand)]
        target: UnarchiveTarget,
    },

    /// Append a note to any entity: a charter, action or Habit (frictionless capture)
    #[command(
        alias = "capture",
        args_conflicts_with_subcommands = true,
        subcommand_negates_reqs = true
    )]
    Jot {
        #[command(subcommand)]
        target: Option<JotTarget>,

        /// The entity: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, or its alias
        #[arg(required = true)]
        reference: Option<String>,

        /// The note to record
        #[arg(required = true)]
        text: Option<String>,

        #[command(flatten)]
        options: JotOptions,
    },

    /// Apply a template or pattern to a charter
    Apply {
        #[command(subcommand)]
        target: ApplyTarget,
    },

    /// Close a charter (sets state to Closed, creates .md if missing)
    Close {
        #[command(subcommand)]
        target: CloseTarget,
    },

    /// Start a service
    Start {
        #[command(subcommand)]
        target: StartTarget,
    },

    /// Synchronize data with external systems
    Sync {
        #[command(subcommand)]
        target: SyncTarget,
    },

    /// Show resolved config and workspace diagnostics
    Debug,

    /// Bounded snapshot: active charters, the unscheduled queue, blockers, and recent completions
    Orient,

    /// Print where each id is stored (file and line), as JSON: ids as arguments or one per line on stdin
    Locate {
        /// Full UUIDs, bare or as urn:uuid: IRIs; read from stdin when none are given
        ids: Vec<String>,
    },

    /// Check workspace coherence: exits 0 clean, 1 warnings, 2 violations
    Doctor {
        /// Emit the diagnosis as JSON for scripting
        #[arg(long, conflicts_with = "fix")]
        json: bool,

        /// Remove fixable unowned sidecar state and calendar collections, then diagnose again
        #[arg(long)]
        fix: bool,

        /// Preview cleanup without writing (requires --fix)
        #[arg(long, requires = "fix")]
        dry_run: bool,
    },

    /// Initialize a project workspace in the current directory, or the user workspace with --user
    Init {
        /// Initialize the user workspace at the configured data_dir instead of the current directory
        #[arg(long)]
        user: bool,

        /// Workspace name to persist (default: the directory name, or the username with --user)
        #[arg(long)]
        name: Option<String>,
    },

    /// Generate shell completion script
    #[command(hide = true)]
    Completion {
        /// Shell to generate completions for
        shell: clap_complete::Shell,
    },

    /// Internal: list completable values (one per line) for shell integration
    #[command(name = "_complete", hide = true)]
    CompleteValues { kind: CompleteKind },
}

/// Types of values that can be completed
#[derive(clap::ValueEnum, Clone, Copy, Debug)]
pub enum CompleteKind {
    /// Charter aliases (falling back to title if no alias)
    Charters,
    /// Workspace names
    Workspaces,
}

// =============================================================================
// Read targets
// =============================================================================

#[derive(Subcommand)]
pub enum ReadTarget {
    /// Read and display plans (workspace-wide by default)
    Plans {
        /// Output mode: table forces table, jsonld emits JSON-LD, ids prints one UUID per line.
        /// Default: table in a terminal, native .ics format when piped.
        #[arg(short, long, value_enum)]
        format: Option<OutputMode>,

        /// Filter plans by charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title
        #[arg(long, conflicts_with_all = ["file", "stdio"])]
        charter: Option<String>,

        /// Include plans from sub-charters recursively (requires --charter)
        #[arg(long, requires = "charter")]
        recursive: bool,

        /// Read from a specific file instead of workspace
        #[arg(long, conflicts_with_all = ["charter", "stdio"])]
        file: Option<PathBuf>,

        /// Read from standard input instead of workspace
        #[arg(long, conflicts_with_all = ["file", "charter"])]
        stdio: bool,

        /// Table column filtering options
        #[command(flatten)]
        table_options: CliTableOptions,
    },

    /// List all discovered charters
    Charters {
        /// Output mode: table forces table, jsonld emits JSON-LD, ids prints one UUID per line.
        /// json carries each charter's document. Default: the charter tree, piped or not.
        #[arg(short, long, value_enum)]
        format: Option<OutputMode>,

        /// Show only explicit (file-backed) charters
        #[arg(long)]
        explicit_only: bool,
    },

    /// Read and display actions
    Actions {
        /// Output mode: table forces table, jsonld emits JSON-LD, ids prints one UUID per line.
        /// Default: table in a terminal, .actions DSL when piped.
        #[arg(short, long, value_enum)]
        format: Option<OutputMode>,

        /// Filter actions by plan: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>
        #[arg(long)]
        plan: Option<String>,

        /// Filter actions by charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title
        #[arg(long)]
        charter: Option<String>,

        /// Filter by context tag (can be specified multiple times; includes tag hierarchy ancestors)
        #[arg(long)]
        context: Vec<String>,

        /// Only show open actions (excludes Completed and Cancelled)
        #[arg(long)]
        open_only: bool,

        /// Filter to specific state(s) (can be specified multiple times; overrides --open-only)
        #[arg(long = "state", value_enum)]
        states: Vec<ActionStateArg>,

        /// Read from a specific .actions file (also loads sibling .actions.jsonld)
        #[arg(long)]
        file: Option<PathBuf>,
    },
}

// =============================================================================
// Show targets
// =============================================================================

#[derive(Subcommand)]
pub enum JotTarget {
    /// Note a live charter found by its reference or title
    Charter {
        /// The charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, its alias, or its title
        query: String,

        /// The note to record
        text: String,

        #[command(flatten)]
        options: JotOptions,
    },
}

fn parse_note_at(text: &str) -> Result<chrono::DateTime<chrono::FixedOffset>, String> {
    clearhead_core::workspace::sidecar::parse_note_instant(text).map_err(|_| {
        "expected a date-time with its UTC offset (2026-09-17T23:28-07:00) or a date (2026-09-17)"
            .to_string()
    })
}

#[derive(Args, Clone, Default, Debug)]
pub struct JotOptions {
    /// Who wrote the note. Defaults to the configured `name` (CLEARHEAD_NAME), then the login name
    #[arg(long)]
    pub by: Option<String>,

    /// Record no author, for a note whose writer is unknown (a migrated log entry)
    #[arg(long, conflicts_with = "by")]
    pub no_by: bool,

    /// When the note was written, instead of now: an ISO 8601 date-time with its UTC offset,
    /// or a date (read as midnight UTC)
    #[arg(long, value_parser = parse_note_at)]
    pub at: Option<chrono::DateTime<chrono::FixedOffset>>,

    /// Print the note and where it would go, without writing
    #[arg(long)]
    pub dry_run: bool,
}

#[derive(Subcommand)]
pub enum ShowTarget {
    /// Show details of a specific plan
    Plan {
        /// The plan: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, or name
        query: String,

        /// File containing the plan. If not provided, uses the default file
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Output mode: table forces table, jsonld emits JSON-LD, ids prints one UUID per line.
        #[arg(short = 'F', long, value_enum)]
        format: Option<OutputMode>,

        /// Table column filtering options
        #[command(flatten)]
        table_options: CliTableOptions,
    },

    /// Show details of a specific action
    Action {
        /// The action: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,

        /// File containing the .actions file. If not provided, workspace search.
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Print the action per actions.schema.json, notes included
        #[arg(long)]
        json: bool,
    },

    /// Show details of a specific charter
    Charter {
        /// The charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title
        query: String,

        /// Print the charter per charters.schema.json, notes included
        #[arg(long)]
        json: bool,
    },

    /// Show an entity's notes, newest last: any charter, action or Habit, closed and archived included
    Notes {
        /// The entity: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, or alias
        query: String,

        /// Print the notes as a JSON array
        #[arg(long)]
        json: bool,
    },
}

// =============================================================================
// Add targets
// =============================================================================

#[derive(Subcommand)]
pub enum AddTarget {
    /// Add a new recurring schedule Plan using the configured iCalendar codec
    Plan {
        /// Name of the plan
        name: String,

        /// Explicit output .ics file path for the new single-event plan file
        #[arg(short, long, conflicts_with = "charter")]
        file: Option<PathBuf>,

        /// Charter to add the plan to: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title. Writes into that charter's plans/ directory.
        #[arg(long, conflicts_with = "file")]
        charter: Option<String>,

        /// Parent plan reference. Plan hierarchy in ICS storage is not implemented yet.
        #[arg(long)]
        parent: Option<String>,

        /// Plan fields (priority, context, description, alias; state is action-only and rejected)
        #[command(flatten)]
        fields: PlanFields,

        /// Schedule fields (DTSTART, RRULE, template binding)
        #[command(flatten)]
        schedule: PlanScheduleFields,

        /// Preview what would be added without writing
        #[arg(long)]
        dry_run: bool,
    },

    /// Add a new action to a charter's .actions file
    Action {
        /// Name of the action
        name: String,

        /// Charter to add the action to: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title. Routes to the charter's .actions file.
        #[arg(long, conflicts_with = "file")]
        charter: Option<String>,

        /// .actions file to add to. If not provided, uses the default file.
        #[arg(short, long, conflicts_with = "charter")]
        file: Option<PathBuf>,

        /// Parent action: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        #[arg(long)]
        parent: Option<String>,

        /// Priority (1-9)
        #[arg(short, long)]
        priority: Option<u32>,

        /// Initial state
        #[arg(short, long, value_enum)]
        state: Option<ActionStateArg>,

        /// Alias for referencing this action
        #[arg(short, long)]
        alias: Option<String>,

        /// Description / note for the action (the `$ ... $` inline note in the DSL)
        #[arg(long)]
        description: Option<String>,

        /// Context tags (`+tag` in DSL, can be specified multiple times)
        #[arg(short, long)]
        context: Vec<String>,

        /// Predecessor reference (`< ref` in DSL, can be specified multiple times)
        #[arg(long)]
        predecessor: Vec<String>,

        /// Mark direct children as implicitly sequential (`~` marker in DSL)
        #[arg(long)]
        sequential: bool,

        /// Do-date as `@` takes it: a start, or a start/end block
        /// (e.g. "2026-04-28T09:00" or "2026-04-28T09:00/2026-04-28T09:30")
        #[arg(long)]
        scheduled_at: Option<String>,

        /// Preview what would be added without writing
        #[arg(long)]
        dry_run: bool,
    },

    /// Create a new charter
    Charter {
        /// Title of the charter
        title: String,

        /// Short alias for the charter
        #[arg(short, long)]
        alias: Option<String>,

        /// Parent charter reference
        #[arg(short, long)]
        parent: Option<String>,

        /// Scaffold from a template (name of .actions file in templates/)
        #[arg(long)]
        template: Option<String>,

        /// Preview what would be created without writing
        #[arg(long)]
        dry_run: bool,
    },
}

// =============================================================================
// Update / Complete / Delete targets
// =============================================================================

#[derive(Subcommand)]
pub enum UpdateTarget {
    /// Update an existing recurring schedule Plan using its observed codec
    Plan {
        /// Plan to update: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, or name
        query: String,

        /// .ics file containing the plan. If not provided, searches the workspace
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// New name for the plan
        #[arg(short, long)]
        name: Option<String>,

        /// Plan fields to update (priority, context, description, alias; state is action-only and rejected)
        #[command(flatten)]
        fields: PlanFields,

        /// Schedule fields to update (DTSTART, RRULE, template binding)
        #[command(flatten)]
        schedule: PlanScheduleFields,

        /// Preview what would be updated without writing
        #[arg(long)]
        dry_run: bool,
    },

    /// Update an action's fields
    Action {
        /// The action: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,

        /// New name
        #[arg(short, long)]
        name: Option<String>,

        /// New priority (1-9)
        #[arg(short, long)]
        priority: Option<u32>,

        /// New state
        #[arg(short, long, value_enum)]
        state: Option<ActionStateArg>,

        /// New do-date as `@` takes it: a start, or a start/end block
        /// (e.g. "2026-04-01T09:00" or "2026-04-01T09:00/2026-04-01T09:30")
        #[arg(long)]
        scheduled_at: Option<String>,

        /// New description / note (replaces the existing `$ ... $` inline note)
        #[arg(long, conflicts_with = "append_description")]
        description: Option<String>,

        /// Text to append to the existing description, separated by one space
        #[arg(long, conflicts_with = "description")]
        append_description: Option<String>,

        /// Context tags (`+tag` in DSL, can be specified multiple times). Replaces the existing set.
        #[arg(short, long)]
        context: Vec<String>,

        /// Predecessor references (`< ref` in DSL, can be specified multiple times). Replaces the existing set.
        #[arg(long)]
        predecessor: Vec<String>,

        /// Mark direct children as implicitly sequential (`~` marker in DSL)
        #[arg(long)]
        sequential: bool,

        /// Scope search to a specific charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title. Makes resolution deterministic when names collide across charters.
        #[arg(long)]
        charter: Option<String>,

        /// File containing the .actions file (sidecar is derived). If not provided, workspace search.
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Preview what would be updated without writing
        #[arg(long)]
        dry_run: bool,
    },

    /// Update a charter's metadata (e.g. set state to Closed before archiving)
    Charter {
        /// Charter to update: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title
        query: String,

        /// New lifecycle state
        #[arg(short, long, value_enum)]
        state: Option<CharterStateArg>,

        /// New title
        #[arg(long)]
        title: Option<String>,

        /// New alias
        #[arg(long)]
        alias: Option<String>,

        /// Preview what would be updated without writing
        #[arg(long)]
        dry_run: bool,
    },
}

#[derive(Subcommand)]
pub enum CompleteTarget {
    /// Deprecated: plans are schedules; complete actions instead
    Plan {
        /// The plan: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, or name
        query: String,

        /// .ics file containing the plan
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Preview what would be completed without writing
        #[arg(long)]
        dry_run: bool,
    },

    /// Complete one active action in place; report open descendants without moving lines
    Action {
        /// The action: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,

        /// Scope search to a specific charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title. Makes resolution deterministic when names collide across charters.
        #[arg(long)]
        charter: Option<String>,

        /// File containing the .actions file (sidecar is derived). If not provided, workspace search.
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Force target to Completed and close open descendants; closed descendants and a matching target keep dates. Nothing to do writes nothing
        #[arg(long)]
        cascade: bool,

        /// Preview what would be completed without writing
        #[arg(long)]
        dry_run: bool,
    },
}

#[derive(Subcommand)]
pub enum DeleteTarget {
    /// Delete a recurring schedule Plan resource
    Plan {
        /// Plan to delete: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, or name
        query: String,

        /// .ics file containing the plan. If not provided, searches the workspace
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Preview what would be deleted without writing
        #[arg(long)]
        dry_run: bool,
    },

    /// Delete an action from the workspace
    Action {
        /// Action to delete: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,

        /// Scope search to a specific charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title. Makes resolution deterministic when names collide across charters.
        #[arg(long)]
        charter: Option<String>,

        /// File containing the .actions file. If not provided, searches the workspace.
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Preview what would be deleted without writing
        #[arg(long)]
        dry_run: bool,
    },
}

// =============================================================================
// =============================================================================
// Query targets — every family evaluates in-process (`sparql` feature) over
// Core's canonical dataset; a minimal build has no query engine.
// =============================================================================

/// Explicit query output format. Without an override, the evaluator chooses
/// from the query family and whether stdout is a terminal. For `raw`/saved
/// queries the machine-readable formats are standards: `json` is SPARQL Results
/// JSON for SELECT/ASK and Turtle/JSON-LD for CONSTRUCT/DESCRIBE; `ndjson`/
/// `ids`/`dot` are the index/graph-family presentation contracts.
#[derive(Copy, Clone, Debug, ValueEnum)]
pub enum QueryFormat {
    /// Pretty-printed human table
    Table,
    /// SPARQL Results JSON (raw/named) or framed nodes (index/tree)
    Json,
    /// One JSON object per line (index family)
    Ndjson,
    /// Semantic JSON-LD document (shaped query families)
    Jsonld,
    /// Bare canonical ids, one per line (feeds `clearhead transact`)
    Ids,
    /// RDF Turtle (CONSTRUCT/DESCRIBE results and graph families)
    Turtle,
    /// Graphviz DOT (graph families)
    Dot,
}

#[derive(Subcommand)]
pub enum QueryTarget {
    /// Run a raw SPARQL query, or a WHERE clause via --where. Executes
    /// in-process against an ephemeral store holding the workspace's
    /// published RDF dataset (default `sparql` feature); the query is
    /// verbatim standard SPARQL — no prefix or parameter injection.
    Raw {
        /// Full SPARQL SELECT query
        #[arg(conflicts_with = "where_clause")]
        sparql: Option<String>,
        /// SPARQL WHERE clause (expanded to a complete standard SELECT)
        #[arg(short = 'w', long = "where", conflicts_with = "sparql")]
        where_clause: Option<String>,
        #[arg(long, value_enum)]
        format: Option<QueryFormat>,
    },
    /// Run a named query: a saved `.sparql` file from the project
    /// (`.clearhead/queries/`) or user (`<config>/queries/`) directory, or a
    /// built-in query — resolved and evaluated in-process.
    #[command(name = "named")]
    Named {
        /// Name of the query (stem of the .sparql file)
        name: String,
        /// Status individual bound to `?STATUS_FILTER` (e.g. `Completed`)
        #[arg(long)]
        status: Option<String>,
        #[arg(long, value_enum)]
        format: Option<QueryFormat>,
    },
    /// Run an index view (ordered, addressable rows). Omit name for "default".
    Index {
        name: Option<String>,
        /// Scope rows to this charter and its sub-charters (a UUID
        /// reference, alias, or title). The charter must declare a stamped `id`; one that doesn't
        /// names `clearhead normalize file <charter.md> --write` as the fix.
        #[arg(long)]
        charter: Option<String>,
        #[arg(long, value_enum)]
        format: Option<QueryFormat>,
    },
    /// Run a tree view. Omit name for "work-map".
    Tree {
        name: Option<String>,
        #[arg(long, value_enum)]
        format: Option<QueryFormat>,
    },
    /// Run a CONSTRUCT graph view. Omit name for "dependencies".
    Graph {
        name: Option<String>,
        #[arg(long, value_enum)]
        format: Option<QueryFormat>,
    },
    /// Walk one action's predecessor chain; the fuzzy query is resolved to a
    /// canonical id here, then forwarded as `index chain --target <iri>`.
    Chain {
        /// The starting action: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,
        #[arg(long, value_enum)]
        format: Option<QueryFormat>,
    },
    /// Print a named or built-in query's SPARQL to stdout
    Show {
        /// Name of the query (index, typed, or freeform)
        name: String,
    },
    /// List available named queries
    List,
}

// =============================================================================
// File operation targets
// =============================================================================

#[derive(Subcommand)]
pub enum FormatTarget {
    /// Format an actions file with proper spacing and layout
    File {
        /// File to format. If not provided, reads from stdin
        path: Option<PathBuf>,

        /// Overwrite the input file with the formatted version
        #[arg(short, long)]
        write: bool,

        /// Formatting style (compact or list)
        #[arg(short, long, value_enum)]
        style: Option<Style>,

        /// Indentation style (spaces or tabs)
        #[arg(long, value_enum)]
        indent_style: Option<Indent>,

        /// Indentation width (for list style or child padding)
        #[arg(short, long)]
        indent_width: Option<usize>,
    },
}

#[derive(Subcommand)]
pub enum LintTarget {
    /// Lint an actions file for errors and warnings
    File {
        /// File to lint. If not provided, reads from stdin
        path: Option<PathBuf>,

        /// Rewrite fixable findings in the file (W018: a bare UUID reference
        /// gains its `#`), then report what remains. Needs a file path.
        #[arg(long)]
        fix: bool,
    },
}

#[derive(Subcommand)]
pub enum NormalizeTarget {
    /// Ensure all actions in a file have UUIDs (formats by default)
    File {
        /// File to normalize. If not provided, reads from stdin
        path: Option<PathBuf>,

        /// Overwrite the input file with the normalized version
        #[arg(short, long)]
        write: bool,

        /// Skip formatting after adding UUIDs
        #[arg(long)]
        no_format: bool,
    },
}

#[derive(Subcommand)]
pub enum PatchTarget {
    /// Apply changes from a secondary patch file to a primary source file
    File {
        /// The primary source file (source of truth)
        #[arg(short, long)]
        primary: PathBuf,

        /// The secondary file containing updates/patches
        #[arg(short, long)]
        secondary: PathBuf,

        /// Overwrite the primary file with the patched version
        #[arg(short, long)]
        write: bool,
    },
}

// =============================================================================
// Collection operation targets
// =============================================================================

#[derive(Subcommand)]
pub enum ArchiveTarget {
    /// Move one fully closed root tree to completed history without changing state
    Action {
        query: String,
        #[arg(long)]
        charter: Option<String>,
        #[arg(short, long)]
        file: Option<PathBuf>,
        #[arg(long)]
        dry_run: bool,
    },
    /// Explain that externally-owned schedules are not archived.
    ///
    /// Use `delete plan` for an explicit schedule deletion and manage generated
    /// actions through their own lifecycle verbs.
    Plans {
        /// Domain path to scope: "health", "health/exercise", etc.
        scope: Option<String>,

        /// Escape hatch: explicit .ics file path for out-of-workspace use.
        #[arg(long, conflicts_with = "scope")]
        file: Option<PathBuf>,

        /// Dry run
        #[arg(long)]
        dry_run: bool,
    },

    /// Move fully closed root trees and sidecars to `.completed.actions`; ineligible trees stay. Workspace-wide by default.
    Actions {
        /// Domain path to scope: "health", "health/exercise", etc. Workspace-wide if omitted.
        scope: Option<String>,

        /// Escape hatch: explicit file path for out-of-workspace use.
        #[arg(long, conflicts_with = "scope")]
        file: Option<PathBuf>,

        /// Dry run: show counts without writing
        #[arg(long)]
        dry_run: bool,
    },

    /// Move a closed or cancelled charter's subtree (as plaintext) into the `archive/` region.
    ///
    /// The charter must have `state: Closed` or `state: Cancelled` in its frontmatter. If the
    /// primary `.actions` file still contains open actions the command refuses unless --force
    /// is given. It also refuses a charter whose document declares no `id`: archival re-stems
    /// files on the charter's UUID, so an undeclared (per-load ephemeral) id must never be
    /// persisted — run `clearhead normalize` to stamp a durable id first.
    Charter {
        /// Charter to archive ('#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title). Omit with --closed to sweep all closed/cancelled charters.
        #[arg(conflicts_with_all = ["closed", "file"])]
        query: Option<String>,

        /// Infer charter from its .md, .actions, .habits.actions or .completed.actions file (e.g. the current editor buffer)
        #[arg(short, long, conflicts_with_all = ["query", "closed"])]
        file: Option<std::path::PathBuf>,

        /// Archive all charters whose frontmatter carries `state: Closed` or `state: Cancelled`.
        #[arg(long, conflicts_with_all = ["query", "file"])]
        closed: bool,

        /// Archive even if open actions remain in the primary `.actions` file.
        #[arg(long)]
        force: bool,

        /// Show what would be archived without writing or deleting anything.
        #[arg(long)]
        dry_run: bool,
    },
}

// =============================================================================
// Apply targets
// =============================================================================

#[derive(Subcommand)]
pub enum ApplyTarget {
    /// Materialize a batch of due occurrences from native Habit definitions
    Habits {
        /// Preview catch-up or fast-forward without writing Actions or sidecars
        #[arg(long)]
        dry_run: bool,

        /// Skip all due, unmaterialized slots for one Habit (alias, '#<uuid or prefix>' (quoted), urn:uuid:<uuid>)
        #[arg(long, value_name = "HABIT")]
        fast_forward: Option<String>,
    },
    /// Instantiate a template into a charter's .actions file
    Template {
        /// Template name (stem of the .actions file in templates/)
        name: String,

        /// Charter to apply to ('#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title). Uses default charter if omitted.
        #[arg(long, conflicts_with = "file")]
        charter: Option<String>,

        /// Explicit .actions file path
        #[arg(long, conflicts_with = "charter")]
        file: Option<PathBuf>,

        /// Preview what would be applied without writing
        #[arg(long)]
        dry_run: bool,
    },
}

// =============================================================================
// Close targets
// =============================================================================

#[derive(Subcommand)]
pub enum CloseTarget {
    /// Close a charter (sets state to Closed, creates .md if missing)
    Charter {
        /// The charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title
        #[arg(conflicts_with = "file")]
        query: Option<String>,

        /// Infer charter from this file path (e.g. the current editor buffer)
        #[arg(short, long, conflicts_with = "query")]
        file: Option<std::path::PathBuf>,

        /// Preview what would be changed without writing
        #[arg(long)]
        dry_run: bool,
    },
}

// =============================================================================
// Cancel targets
// =============================================================================

#[derive(Subcommand)]
pub enum CancelTarget {
    /// Cancel an action (sets state to Cancelled)
    Action {
        /// The action: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,

        /// Scope search to a specific charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title. Makes resolution deterministic when names collide across charters.
        #[arg(long)]
        charter: Option<String>,

        /// File containing the .actions file (sidecar is derived). If not provided, workspace search.
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Force target to Cancelled and cancel open descendants; closed descendants and a matching target keep dates. Nothing to do writes nothing
        #[arg(long)]
        cascade: bool,

        /// Preview what would be cancelled without writing
        #[arg(long)]
        dry_run: bool,
    },
}

// =============================================================================
// Reopen targets
// =============================================================================

#[derive(Subcommand)]
pub enum ReopenTarget {
    /// Reopen one closed action in the active file (NotStarted, date cleared)
    Action {
        /// The closed active action: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,

        /// Scope search to a specific charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title. Makes resolution deterministic when names collide across charters.
        #[arg(long)]
        charter: Option<String>,

        /// Active .actions file; archived lines refuse and name unarchive and their root. Otherwise workspace search.
        #[arg(short, long)]
        file: Option<PathBuf>,

        /// Reopen every closed member, preserving open members; nothing closed writes nothing
        #[arg(long)]
        cascade: bool,

        /// Preview what would be reopened without writing
        #[arg(long)]
        dry_run: bool,
    },
}

#[derive(Subcommand)]
pub enum UnarchiveTarget {
    /// Move a whole archived root tree back; plain unarchive preserves states and dates
    Action {
        /// The archived root: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or name
        query: String,
        /// Scope search to a specific charter: '#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title
        #[arg(long)]
        charter: Option<String>,
        /// Active .actions file whose completed sibling holds the tree; otherwise workspace search
        #[arg(short, long)]
        file: Option<PathBuf>,
        /// Reopen the root after moving it
        #[arg(long)]
        reopen: bool,
        /// Reopen closed descendants too (requires --reopen)
        #[arg(long, requires = "reopen")]
        cascade: bool,
        /// Preview what would be unarchived without writing
        #[arg(long)]
        dry_run: bool,
    },
}

#[derive(Subcommand)]
pub enum ExportTarget {
    /// Export plans to calendar format (iCalendar)
    #[command(alias = "calendar")]
    Plans {
        /// Reference to export (charter/action alias or entity UUID, or .actions file)
        #[arg(value_name = "REFERENCE")]
        reference: Option<String>,

        /// Output file path. If not provided, writes to stdout
        #[arg(short, long)]
        output: Option<PathBuf>,

        /// Only export open plans (pending, in-progress, blocked)
        #[arg(long)]
        open_only: bool,

        /// Include sub-charters when exporting a charter reference
        #[arg(long, requires = "reference")]
        recursive: bool,
    },

    /// Export the whole workspace as its canonical RDF dataset — a
    /// deterministic, replaceable publication snapshot of the validated
    /// plaintext workspace, one named graph per workspace. Always available
    /// (no query engine involved); `--workspace <name>` selects.
    Workspace {
        /// RDF serialization (default: trig)
        #[arg(long, value_enum)]
        format: Option<RdfExportFormat>,

        /// Output file path. If not provided, writes to stdout
        #[arg(short, long)]
        output: Option<PathBuf>,
    },
}

/// RDF serialization for `export workspace`. Dataset formats (TriG, N-Quads)
/// preserve each workspace's `urn:clearhead:workspace:<uuid>` named graph;
/// JSON-LD carries graph identity via `@graph`; Turtle is graph-only and drops
/// the graph label. All serialize the same Core projection.
#[derive(Copy, Clone, Debug, ValueEnum)]
pub enum RdfExportFormat {
    /// TriG (default) — dataset syntax, preserves the workspace named graph
    Trig,
    /// N-Quads — line-based dataset syntax, preserves the workspace named graph
    Nquads,
    /// Flat/expanded JSON-LD with @context
    Jsonld,
    /// Turtle — graph-only: emits the triples, drops the graph label
    Turtle,
}

#[derive(Subcommand)]
pub enum ImportTarget {
    /// Import recurring VEVENT/VTODO Plan resources into vdir storage
    Plans {
        /// Source .ics file containing recurring VEVENTs or VTODOs
        source: PathBuf,

        /// Target charter ('#<uuid or prefix>' (quoted), urn:uuid:<uuid>, alias, or title). Defaults to source filename stem.
        #[arg(long)]
        charter: Option<String>,

        /// Overwrite existing plan files when the imported component UID already exists.
        #[arg(long)]
        overwrite: bool,

        /// Preview what would be imported without writing
        #[arg(long)]
        dry_run: bool,
    },
}

// =============================================================================
// Service targets
// =============================================================================

#[derive(Subcommand)]
pub enum StartTarget {
    /// Start the Language Server Protocol (LSP) server
    Lsp,
}

#[derive(Clone, Copy, ValueEnum, Debug)]
pub enum ConflictResolutionArg {
    /// Prefer the action file's value
    Action,
    /// Prefer the calendar `.ics` value
    Calendar,
}

#[derive(Subcommand)]
pub enum SyncTarget {
    /// Backfill action-created telemetry records for existing actions
    Events {
        /// File to sync. If not provided, uses the default file
        file: Option<PathBuf>,

        /// Dry run: show what would be synced without writing to DB
        #[arg(long)]
        dry_run: bool,
    },
    /// Reconcile one-off and recurring Action realizations with configured Plan resources
    ///
    /// Every field that can be reconciled safely is applied. Exits 2 when
    /// conflicts remain for a person to decide (also on --dry-run), and 1 when
    /// the sync cannot run.
    Calendar {
        /// Accept deletions even when every calendar collection with sync history is empty
        #[arg(long)]
        force_delete: bool,

        /// Dry run: show what would be changed without writing
        #[arg(long)]
        dry_run: bool,

        /// Resolve calendar conflicts by explicitly choosing one side
        #[arg(long, value_enum)]
        conflict: Option<ConflictResolutionArg>,

        /// Apply --conflict only to this action: '#<uuid or prefix>' (quoted) or urn:uuid:<uuid>
        #[arg(long, requires = "conflict")]
        action: Option<String>,
    },
}

// =============================================================================
// Shared value enums
// =============================================================================

/// Output mode for read commands — overrides TTY-aware default.
///
/// Default (no flag): table in a terminal, native file format when piped.
#[derive(Clone, Copy, ValueEnum, Debug, PartialEq)]
pub enum OutputMode {
    /// Force human table output (even when piped)
    Table,
    /// Canonical JSON — actions conform to the specifications actions schema.
    Json,
    /// JSON-LD (RDF graph form) for semantic tools.
    JsonLd,
    /// One UUID per line — for xargs and reference piping
    Ids,
}

/// CLI-specific style enum that maps to library's FormatStyle
#[derive(Clone, Copy, ValueEnum)]
pub enum Style {
    /// Compact: metadata on same line
    Compact,
    /// List: metadata on separate indented lines
    List,
}

impl From<Style> for clearhead_core::format::FormatStyle {
    fn from(s: Style) -> Self {
        match s {
            Style::Compact => clearhead_core::format::FormatStyle::Compact,
            Style::List => clearhead_core::format::FormatStyle::List,
        }
    }
}

/// CLI-specific indent enum that maps to library's IndentStyle
#[derive(Clone, Copy, ValueEnum)]
pub enum Indent {
    /// Use spaces for indentation
    Spaces,
    /// Use tabs for indentation
    Tabs,
}

impl From<Indent> for clearhead_core::format::IndentStyle {
    fn from(i: Indent) -> Self {
        match i {
            Indent::Spaces => clearhead_core::format::IndentStyle::Spaces,
            Indent::Tabs => clearhead_core::format::IndentStyle::Tabs,
        }
    }
}
