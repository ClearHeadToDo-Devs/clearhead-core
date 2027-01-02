# Changelog

All notable changes to clearhead-core will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/), and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Changed

- Declares specification v0.18.1, whose graph example writes its references with a hash. CI now runs the `spec-conformance` tests of Core and the CLI against it.

### Added

- A charter's own frontmatter `predecessors` are read, resolved as `base`'s are, kept by a rewrite of the charter, and projected as `app:after` and `app:waitsOn` on the charter. They do not reach the actions it holds. `Charter` and `MarkdownCharter` gain a `predecessors` field; code that builds them field by field passes `predecessors: vec![]`.

## [0.16.0] - 2027-01-02

Included in the ClearHead 0.16.0 binary release. Declares specification v0.18.0 and uses registry tree-sitter-actions `=0.15.0`.

### Added

- `Bound::zone`, the IANA zone a written time names. It is never set together with `offset`. Code that builds a `Bound` field by field passes `zone: None` for the old behaviour.
- `charter_stem` is public: the one definition of the name a charter's files share.
- The `unreadable-time` lint error. A time that does not parse makes its document untrusted, so nothing rewrites it.

### Changed

- `WORKSPACE_SCHEMA_URL` and `CHARTER_METADATA_SCHEMA_URL` name no release (platform Decision 82).

## [0.15.1] - 2026-12-28

Included in the ClearHead 0.15.1 binary release. Declares specification v0.16.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- `WorkspacePath` implements `FromStr`, so `"a/b".parse()` works; `TryFrom<&str>` stays.

## [0.15.0] - 2026-12-23

Included in the ClearHead 0.15.0 binary release. Declares specification v0.16.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- `unreadable_reason` says why a plans resource does not read cleanly (ics_schedule_spec.md, VEVENT-only integration), and `SyncReport::held` lists such resources by path and reason. Workspace assembly reports each as a `held-calendar-file` violation.

### Removed

- `DescriptionUpdate`. `ActionUpdate::description` is now `Option<String>` and always replaces; additions are notes.

### Changed

- `plan_habit_catch_up` takes `moved`, the start each waiting occurrence edit moves its slot to (`moved_starts` reads them from the Habit's sidecar facts): such a slot arrives at that start instead of at the slot (specification `process.md`, Habits). Callers pass an empty map for the old behaviour.
- `plan_habit_exports` takes `hold_absent`: while a calendar resource is held, a synced Habit whose series is missing is neither completed nor written again. Callers pass `false` for the old behaviour.

## [0.14.0] - 2026-12-19

Included in the ClearHead 0.14.0 binary release. Declares specification v0.15.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- `plan_one_off_sync_in` takes the sync host's zone: a one-off whose block both sides agree on, but which the calendar holds in another form than sync writes (a date as a DATE-TIME; a time without a zone floating, in UTC or in a zone other than the host's), is pushed again (platform Decision 77). `plan_one_off_sync` keeps its behaviour. `ICSPlan::start_zone`, a new public field, carries DTSTART's TZID, so code that builds the struct by hand must set it.

### Fixed

- A series sync last wrote in the host's previous zone (the merge base's `habit_block` frame) keeps its wall time when the host's zone changes (platform Decision 77, specification Unreleased): it is read in the host's zone, its master, overrides, `EXDATE`/`RDATE` and waiting overrides are relabelled into it, and the master is pushed. It used to read as a calendar edit in another zone, a conflict on every run, and waiting overrides keyed `F:` were dropped as naming no occurrence. A one-off mirror drops VTIMEZONEs no time names any more. New `habit_time::rezone` and `prune_zones`.
- A local edit of an occurrence of a Habit without a zone writes its override in the series master's IANA zone (platform Decision 77), as a new override already did; the floating block used to replace it. The merge base keeps the block without a zone, so the next sync is idle.

## [0.13.0] - 2026-12-19

Included in the ClearHead 0.13.0 binary release. Declares specification v0.14.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- Calendar sync writes a Habit whose block has no zone in the sync host's IANA zone (platform Decision 77): `DTSTART;TZID=<host>` with a VTIMEZONE built from chrono-tz through the new `calcard` dependency (MIT/Apache-2.0, 4 new crates). A floating series already on the calendar is rewritten once in the host's zone; its `F:` slot keys and occurrence ids do not change. `plan_habit_exports` and `adopt_series` take the host zone (`None` keeps writing floating), and `SeriesBlock::local`, `from_planned` and `peer` take it too.
- One-off Plans are written the same way: `CalendarSyncPreparationInput::host_zone` (a new public field, so code that builds the struct by hand must set it) and a `host` argument on `render_action_mirror`. A floating one-off already on the calendar is rewritten only when its time changes. `action_to_vtodo` and `actions_to_icalendar`, which export without a host, still write floating.

### Fixed

- An occurrence override whose `RECURRENCE-ID` names no instance of its series master's recurrence set (RFC 5545 3.8.4.4) is held and reported, not kept in `pending_overrides` (ics_schedule_spec.md). A pending override whose slot key names no instance is dropped with a warning; a key Core cannot read is kept. New `HabitSchedule::contains`.
- A zoned or UTC `RECURRENCE-ID` on a series whose `DTSTART` is floating names the slot at that moment in the sync host's zone (platform Decision 77, specification Unreleased), and the moved block comes in as host-zone time without a zone. It used to key in its own frame (`U:`), never matching the series' `F:` slots, so the move waited forever. `slot_key` and `overlay` in `workspace::calendar::habit_occurrences` take whether the series is in the host's zone.
- A calendar `DTEND` equal to a date-time `DTSTART` reads as no end (RFC 5545 3.6.1), for one-off Plans and Habit series alike. It used to read as a zero-length block, so a calendar adding one rewrote the Habit's `@` as `start/start`.

## [0.12.0] - 2026-12-18

Included in the ClearHead 0.12.0 binary release. Declares specification v0.13.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- `Finding::decision` and `workspace::calendar::undecided::CalendarDecision` (with `Disagreement` and `Choice`): what a person can choose on a calendar finding, as data. `Finding` gains a public field, so code that builds one by hand must set it.
- `SyncReport::conflict_decisions`: each conflict a sync leaves, as a `CalendarDecision`. `Disagreement::shown` carries both values as one line of text (not serialized); code that builds a `Disagreement` by hand must set it.

## [0.11.0] - 2026-12-17

Included in the ClearHead 0.11.0 binary release. Declares specification v0.13.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- `workspace::calendar::undecided`: `CalendarUndecided` and `undecided_findings` turn what a sync left undecided into doctor findings; `SyncReport::undecided` lists the ids.
- `PlansSyncStore::undecided`, which `prepare_sync` writes and `DoctorEvidence::calendar_undecided` carries to `diagnose`. Both structs gain a public field, so code that builds them by hand must set it.

## [0.10.2] - 2026-12-17

Included in the ClearHead 0.10.2 binary release. Declares specification v0.12.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- `SyncReport::unschedules` says whether an Action without `@` gives up its Plan, from the merge outcome.

### Fixed

- `plan_one_off_sync` merges the block of an Action without `@` as one value, so a bound the calendar changed, or a missing base, is a conflict over the whole block.

## [0.10.1] - 2026-12-17

Included in the ClearHead 0.10.1 binary release. Declares specification v0.12.0 and uses registry tree-sitter-actions `=0.14.0`.

### Fixed

- `parse_ics` returns an error for a Plan whose DTSTART or DTEND is present but unreadable, including a UTC time with a TZID that is not UTC and a zone it cannot resolve, instead of skipping the component; a UTC time whose TZID names UTC reads as UTC (Decision 10).
- An escaped comma in CATEGORIES still separates contexts with icalendar 0.17.17.

## [0.10.0] - 2026-12-16

Included in the ClearHead 0.10.0 binary release. Declares specification v0.12.0 and uses registry tree-sitter-actions `=0.14.0`.

### Changed

- **Breaking:** `MarkdownCharter::plans_dir` is `Option<PathBuf>`: the id the charter's document declares, or `None` when no document declares one. `charter_collection(id)` replaces `charter_collection_from_anchor`; `plan_output_path` and `action_mirror_path` return `None` for a charter without a collection; `plan_collection_name` replaces `infer_plan_charter_name`, and `charter_plans_dir_relative`, `infer_plan_parent` and their `_for_workspace` forms are removed.
- `plan_habit_exports` warns instead of exporting a Habit whose charter has no collection.
- A synced import into a charter with no actions file goes to `next.actions` beside a `README.md`, not `README.actions`.

## [0.9.0] - 2026-12-16

Included in the ClearHead 0.9.0 binary release. Declares specification v0.11.0 and uses registry tree-sitter-actions `=0.14.0`.

### Added

- `plan_charter_rename` plans the text rewrites of a charter rename: the charter's alias, and every `*alias`, alias path segment and `parent:` that resolves to it, in live, completed and archived files. Moving files stays with the host.

## [0.8.0] - 2026-12-16

Included in the ClearHead 0.8.0 binary release. Declares specification v0.11.0 and uses registry tree-sitter-actions `=0.14.0`.

### Changed

- **Breaking:** the recurring-Plan sync path is removed: token stamping, materialized-occurrence resolution, master roll-forwards, `expand.rs` and the recurring ICS readers and writers. Habits in habits files replace it.
- **Breaking:** a stamped occurrence and its steps take the template line's alias plus the occurrence's date, not the Habit's alias.
- **Breaking:** same-UID calendar kind changes are proposed against the merge base and resolved by an explicit accept, revert or defer.
- `ICSPlan` and `PlanActionProjection` carry `planned`, the block in the frame the calendar wrote it.

### Added

- Native Habit series merge name, rule, description, block and exceptions; occurrence overrides merge into their Actions, unarrived ones wait in the sidecar, and local occurrence edits push as overrides.
- Calendar adoption turns a recurring event made elsewhere into a Habit; catch-up expands DATE, floating, offset and IANA frames with RDATE and EXDATE.
- A series deleted on the calendar completes its Habit (Decision 73); a new UID is always a new event.
- Lint W019: an open Habit whose rule has run out.

### Fixed

- Catch-up records occurrence merge bases only for a pushed series, so a never-synced workspace is not mistaken for a lost calendar.
- New calendar events keep their written frame; floating one-offs are written floating.
- One-off events merge name and description both ways and keep peer alarms.

## [0.7.0] - 2026-12-05

Included in the ClearHead 0.7.0 binary release. Declares specification v0.10.0 and uses registry tree-sitter-actions `=0.14.0`.

### Changed

- **Breaking:** a reference starting with `#` is a UUID reference (a full UUID or a unique prefix of 4 or more hex digits), and a bare reference is always an alias or alias path. A `urn:uuid:` IRI with a full UUID is also a UUID reference. Names are never references, and a UUID reference that matches nothing is an error, never a name search (platform Decision 65).

### Added

- Lints W018 (a bare reference that names a UUID; fixable by inserting `#`) and W011 (an ambiguous `#` prefix). `fix_bare_uuid_references` applies the W018 fixes.
- A bare UUID prefix that matches no alias gets a hint toward `#prefix`.
- Native Habits export to the calendar, and calendar edits to a series (name, rule, description, block, exceptions) and to single occurrences merge back into the Habit and its Actions.

### Fixed

- Calendar sync refuses to run when the plans collection is missing or every collection with sync history is empty, instead of unscheduling Actions. A deletion is accepted only for an identity sync has observed.
- A one-off calendar event keeps its Action's identity across syncs instead of creating a second Action.
- Calendar moves keep each schedule bound's written time zone and precision.
- Frontmatter `parent` keeps accepting a full bare UUID.

## [0.6.0] - 2026-11-27

Included in the ClearHead 0.6.0 binary release. Specification v0.8.0 and registry grammar `=0.13.0` are unchanged.

### Added

- Native Habit stamping derives stable occurrence and template-step IDs, remaps internal waits, and rebases windows in the series frame. A bounded catch-up planner skips excluded, live, and archived slots without keeping a cursor.
- Native sidecar lineage keeps the Habit UUID and original slot distinct from a legacy Plan link. Fast-forward records explicit slot exclusions rather than shifting the recurrence anchor.

### Fixed

- Refuse template-step recurrence and ancestor waits before generation. Read-only Core still runs Habit planning and identity tests without the optional formatter.

## [0.5.0] - 2026-11-26

Included in the ClearHead 0.5.0 binary release. Declares specification v0.8.0 and uses registry tree-sitter-actions `=0.13.0`. Git conflict markers and some charter wait and `base` behavior implement parts of v0.9.0 ahead of adopting the full release.

### Added

- `semantic_merge` reconciles action fields, nesting, and sibling order by UUID. `merge_source` preserves clean edits, renders independently resolvable Git conflict regions, and identifies files that need a text merge instead.
- Workspace readers classify native Habits, named templates, active actions, and history separately. Habit readers preserve recurrence rules, validate definitions, and keep template steps out of executable action collections. Native Habits have zone-independent slot identity; this release does not generate occurrences.
- Notes are read as a workspace-wide union and appear in JSON projections. `note_sidecars` identifies the same owner for native serialized appends and `doctor` checks. Reads preserve timestamp order, ties, and absent authors; doctor relocates misplaced logs and does not delete orphan notes.

### Changed

- A charter can be an action's predecessor, and charter `base` conditions reach the actions it holds across descendant charters.
- Unresolved Git markers produce `E010`; strict parsing and `TrustedDocument` refuse conflicted source, so semantic operations cannot rewrite it.
- Sidecar rewrites preserve unknown keys and use two-space JSON with a trailing newline.

### Removed

- `append_log_entry`. New notes go to sidecars; charter `## Log` remains legacy read-only text.

## [0.4.0] - 2026-11-05

Included in the clearhead 0.4.0 binary release. Declares specification v0.5.0 and pins registry tree-sitter-actions `=0.11.1`; schema URLs move to `v0.5.0`. **v0.5.0 Habits are only partly implemented:** the domain and graph below, with no habits-file reader, occurrence generation or calendar migration yet.

### Added
- `domain::Habit` and `NativeOccurrence`: native Habit definitions using the Action state vocabulary, a required rule and recurrence anchor, closed dates only on terminal states, and separate template children; canonical Habit JSON export. The application graph projects them with `app:occurrenceOf` and canonical STRING slots, independent of transport identifiers.
- `action_lifecycle`: the shared close, reopen and move transitions, with `expand_cascade`, `tree_root`, `prepare_action_move` and `MoveMode`; `prepare_transaction_with_occurrences` and `fold_materialized_occurrence_resolution` for occurrence closure.
- `ActionState::is_terminal`, `VerbError::already_closed` and `require_open_action`; `unique_selector_match` and `unique_selector_match_pair` resolve one selector across the active and completed files.

### Changed
- Closing is a state change in place and archival moves whole root trees (platform Decisions 58 and 59; Core Decision 2 amended for `--cascade`). `plan_action_archive` takes root trees.
- A recurrence (`R:`) in an actions file is an `action-parse-error` for its root tree, so no write drops a rule `Action` cannot hold.

### Removed
- `close_subtree`, `reopen_subtree`, `prepare_close_action_subtree`, `prepare_reopen_action_subtree`, `prepare_action_archive` and their `PreparedCloseOutcome` and `PreparedReopenOutcome`: superseded by `action_lifecycle`.

## [0.3.1] - 2026-10-14

Source snapshot included in the clearhead 0.3.2 binary release; crates.io publication is not part of this delivery.

### Added
- `grammar_version()`: the linked tree-sitter-actions release, read from the parser's ABI 15 metadata (`v0.10.0`), beside `SPECIFICATION`.

### Changed
- Implements specification v0.3.0 (was v0.2.0): `SPECIFICATION` and the workspace and charter-metadata schema URLs move to `v0.3.0`. The schemas differ from v0.2.0 only in their `$id`s. This adopts the existing specification release without adding semantics.

## [0.3.0] - 2026-10-06

The accumulated entries below were already included in the published Core 0.3.0 source.

### Added
- `rdf::app::project_app`: the application graph (`app:` vocabulary, specifications `ontology.md`, Decision 45), projected from a `DomainModel`, host-supplied `app::Locations` (`Locations::of(&Workspace)`), the workspace config and the viewer's zone. Written times are as written; `notBefore`, `lateFrom` and `durationMinutes` are derived in the zone. The graph fixture's `expected-app.ttl` is its conformance test. The CLI's queries read it.
- `Bound::xsd`, `Bound::end_instant_in`, `Planned::duration_in`: the as-written XSD form and zone-aware instants.
- `app:plannedFrom`, the planned start's instant in the viewer's zone, so queries compare `@` without reading the written value. The Turtle, TriG and JSON-LD serializers declare the `app:` and `skos:` prefixes.
- `WorkspaceRead::objective_files` and `Workspace::objective_files`: each objective's data-root-relative file. `Workspace::with_objectives` takes them.

### Changed
- `Action::due_date` is a `domain::time::Due` window (`:end` or `:start/end`, platform Decision 48), not a `DateTime`. Each `Bound` keeps the precision it was written at, so a date-only deadline is written back as a date instead of `T00:00`. `Due::late_from` and `Due::not_before` give the half-open window's instants. Calendar sync sees only the deadline; the window's start is never placed.
- `parse_iso8601_datetime` moved from `workspace::actions::parser` to `domain::time`.
- `Bound` is its written form (platform Decision 52): `local`, the written `offset` if any, and `precision`. The `at` field is now `at()`, resolved in the local zone, or `at_in(zone)`; `resolve_local` resolves a local time as RFC 5545 does (first occurrence when it occurs twice, the offset before the gap when it does not occur). Text round-trips exactly, so a written offset is no longer rewritten as local time, and a time with an offset but no seconds, or in a spring-forward gap, no longer fails to parse and drops its field.

- `Action::created_at` and `completed_at` are `Option<domain::time::Bound>` (Decision 52): `^` and `%` are kept as written, so `format` no longer rewrites a written offset into local time, a date into `T00:00`, or drops seconds. Times the host stamps or imports are `Bound::minute` of the local instant, written as before; `.at()` gives the instant. The canonical JSON and `app:closed`/`dcterms:created` carry the written form.

- `rdf::app::APP_NS` is `https://clearhead.dev/vocab/app/v1#` (platform Decision 49); saved queries declaring the old `app:` IRI must update it.

### Removed
- The v4 projection (`rdf::project_domain`, `rdf::serialize_domain`), the `ws:` workspace-snapshot layer (`rdf::project_workspace_snapshot`, `rdf::WorkspaceSnapshot`) and the v4 namespace constants and fixtures (platform `retire-v4`). The application graph (`rdf::app`) is the only projection; the serializers declare only its prefixes.
- `Metric::review_date`: reviewing a metric is an action (specifications, 2026-10-03). Frontmatter that still has `review_date` loads unchanged; the key is ignored.

## [0.1.0] - 2026-02-01

### Added
- Initial extraction of core business logic from clearhead-cli
- Core domain models: `Action`, `ActionList`, `ActionState`, `Recurrence`
- Higher-level domain models: `Plan`, `PlannedAct`, `ActPhase`, `DomainModel`
- Tree-sitter parsing integration for `.actions` DSL format
- Format conversions: DSL, JSON, RDF/TTL, Table
- CRDT synchronization algorithms for distributed conflict resolution
- SPARQL query engine integration via Oxigraph
- Document save pipeline with diff detection and sync decisions
- Comprehensive linting and validation rules
- Pure business logic with zero environmental dependencies

### Design Principles
- Environment-agnostic: no filesystem, network, or configuration dependencies
- Can run in WASM, embedded systems, web services, or any Rust environment
- Pure functions where possible, explicit parameters over implicit config
- Suitable as a library for multiple frontend implementations

[Unreleased]: https://github.com/ClearHeadToDo-Devs/clearhead-core/compare/v0.1.0...HEAD [0.1.0]: https://github.com/ClearHeadToDo-Devs/clearhead-core/releases/tag/v0.1.0
