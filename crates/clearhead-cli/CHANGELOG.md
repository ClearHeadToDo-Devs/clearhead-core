# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),

## 0.16.0 - 2027-01-02

Ships Core 0.16.0, specification v0.18.0 and grammar v0.15.0. A written time can name its zone and keeps it through a calendar sync, a time ClearHead cannot read is never erased, and actions can move between charters. Earlier releases cannot read a time with a zone, so upgrade every machine that shares a workspace before writing one.

### Added

- **A time can name its zone:** `@2027-03-10T09:00[America/Los_Angeles]`. It is that moment wherever it is read, goes to the calendar with its own TZID, and keeps its zone when the calendar moves it. Each end of a range keeps its own zone, and a Habit's occurrences keep the Habit's.
- `move action <action>... --to <charter>` moves root actions, with their children, notes and calendar event, to another charter. `--as-root` lets a child move, and `--dry-run` lists what would change. Between workspaces it refuses actions tied to a calendar event or a Habit, and moves that would split a predecessor from its action.
- LSP: hover shows the notes of what is under the cursor, and an inlay hint marks an action that has notes.
- `show charter` lists the charter's legacy Log after its notes.

### Changed

- New and rewritten files name their schema without a release, such as `https://clearhead.dev/schemas/workspace.schema.json`. Files with an older URL still load.
- The hint for activating a charter prints its alias instead of its UUID. `--charter <alias>` fails when more than one workspace has that alias, where it used to take the first.
- `file` seeds an implicit `charters/README.md` as `next`, not `charters`.

### Fixed

- **A time ClearHead cannot read is no longer erased.** Changing one action in a file used to drop a time like `@2027-13-45T09:00` from another. Commands now leave such a file unchanged and name the line and the time. Until it is fixed, the file's actions are hidden and calendar sync stops, as with a syntax error.

## 0.15.1 - 2026-12-28

Ships Core 0.15.1; specification v0.16.0 and grammar v0.14.0 are unchanged. Commands behave as in 0.15.0.

### Added

- Releases carry `clearhead-aarch64-linux-android.tar.xz`, with `clearhead` and `clearhead-lsp` for Termux on a phone.

## 0.15.0 - 2026-12-23

Ships Core 0.15.0 and specification v0.16.0; grammar v0.14.0 stays pinned. A calendar file that does not read cleanly is held instead of read as a deletion, a moved occurrence arrives at its new time, and `update action --append-description` is gone.

### Removed

- `update action --append-description`. Use `--description` to replace the description, and `clearhead jot` to add what happened: a note carries its own time and writer.

### Changed

- `apply habits` materializes an occurrence that a calendar edit moved when its new time arrives, not its original slot: moved earlier, it appears early; moved later, not before the new time. An occurrence moved from Sunday to Saturday used to appear on Sunday, a day after the time it was moved to.

### Fixed

- `sync calendar` holds a calendar file that does not read cleanly (it does not parse, holds no event, or an event lacks a UID, a title or a start): it leaves the file as it is, prints `held <path>: <reason>`, and exits 2 like a conflict. While a file is held, no event is read as deleted, so a linked action keeps its schedule and a Habit stays open; everything else syncs. A file with one line ending in a bare LF used to hide its event's UID, and sync unscheduled the action or completed the Habit. A file that does not parse used to stop the whole sync.
- `sync calendar --conflict … --action` accepts an action's or Habit's alias, as other verbs do. It used to answer "no unresolved calendar conflict matches" for an alias even when that action had a conflict; only an id worked.
- `sync calendar` leaves a recurring event alone when it cannot take it in as a Habit (a title on two lines, say): it warns and writes nothing. With `plan_component` set to `vtodo` it used to convert the event to a recurring task anyway, which sync does not read.
- In a terminal, a kind change deferred at `sync calendar`'s prompt is listed in one line in the report (`kind change deferred: <name> #<id>`). The whole proposal used to print a second time.
- `sync calendar --revert` works for a Habit whose event lost its recurrence while an occurrence move was waiting for its slot. It used to fail with "cannot recreate a Habit resource with pending occurrence overrides". The series comes back with the move on it, and a move the phone dropped along with the recurrence is put back.
- `sync calendar --accept` for a Habit whose event lost its recurrence keeps a rename or description edit the phone made in the same edit: the new one-off takes it, and a name changed on both sides is a conflict. The local name used to overwrite the phone's.
- A Habit reopened after its series was deleted on the calendar is published again even if a phone move was waiting for one of its occurrences. Sync used to skip it on every run with "not exported: cannot recreate a Habit resource with pending occurrence overrides".
- `doctor` reports a held calendar file as an error (`held-calendar-file`), with the reason, so a held file shows up beside the other findings and not only in sync's output.

## 0.14.0 - 2026-12-19

Ships Core 0.14.0 and specification v0.15.0; grammar v0.14.0 stays pinned. Changing this machine's time zone keeps every time's wall time, and one-offs go back to the calendar in the form sync writes for them.

### Changed

- `sync calendar` writes every one-off back in the form it writes for the text, once both sides agree on the time: a date as an all-day date, and a time without a zone in this machine's zone (platform Decision 77). A one-off the calendar holds floating, in UTC or in another zone (a phone's edit, or one written before 0.13.0) is rewritten once, at the same moment; its text does not change.

### Fixed

- Changing this machine's time zone, by renaming it (`US/Pacific` to `America/Los_Angeles`) or moving to another, keeps every Habit's wall time: `sync calendar` rewrites the series and its moved occurrences in the new zone, and waiting phone moves still find their occurrence (platform Decision 77). The series used to conflict on every run, and a waiting move was dropped. One-offs moved across zones keep their time too, and the old zone's definition leaves the calendar file.
- Moving one occurrence of a Habit without a zone here now writes the move to the calendar in the series' zone, as the series is. It used to go out as a floating time, so devices in other zones showed it at a different moment (platform Decision 77).

## 0.13.0 - 2026-12-19

Ships Core 0.13.0 and specification v0.14.0; grammar v0.14.0 stays pinned. The sync host owns the time zone: a time without a zone goes to the calendar in this machine's zone, and phone edits made in other zones land where they should.

### Added

- `sync calendar` writes a Habit without a zone in this machine's zone (`TZ` when it names an IANA zone, else the system's), with a VTIMEZONE, so every device shows it at the same moment (platform Decision 77). A Habit already on the calendar as a floating time is rewritten once; its occurrences keep their ids. A `TZ` that names no IANA zone (such as `UTC0`) keeps writing floating times.
- One-off Actions without a zone go to the calendar in this machine's zone too, as events or tasks, and so does an event a reverted kind change writes back. A one-off already on the calendar as a floating time keeps it until its time changes here.

### Fixed

- A Habit time pulled from the calendar on the minute is written to the minute (`@2026-12-12T12:00`), as one-off times already were, not with `:00` seconds. Text already written with seconds changes on the next pull of that time.
- A phone move that names no occurrence of its Habit's series (a date past its last one, or one an EXDATE removes) is no longer saved to wait forever: `sync calendar` leaves it on the calendar and warns about it on every run. A waiting move saved by an earlier version that names no occurrence, such as one keyed in another time frame, is dropped with a warning.
- A phone that moves one occurrence of a Habit written without a zone, and names that occurrence with a zone, now moves that occurrence: the time is read in this machine's zone (platform Decision 77). The move used to wait forever, unmatched.
- A calendar app that adds an end equal to an event's start no longer changes the Action or Habit: `sync calendar` reads it as no end, as RFC 5545 does. It used to rewrite `@2026-11-29T12:00` as `@2026-11-29T12:00:00/2026-11-29T12:00:00`.

## 0.12.0 - 2026-12-18

Ships Core 0.12.0; specification v0.13.0 and grammar v0.14.0 stay pinned. Calendar conflicts can be decided from a terminal prompt or from `doctor --json`.

### Added

- `doctor --json` gives each `calendar-conflict` and `calendar-kind-change` finding a `decision`: the item, each field that differs with its value here and on the calendar, and each choice with the command that makes it, so a client can offer the choice without reading the message.
- In a terminal, `sync calendar` shows each conflict no flag settled, with both values, and asks: keep here, take the calendar's, or defer. One run can settle each conflict its own way. A blank line or the end of input defers; off a terminal it never asks.

## 0.11.0 - 2026-12-17

Ships Core 0.11.0 and specification v0.13.0; grammar v0.14.0 stays pinned. `doctor` tells you when calendar sync needs you to decide.

### Added

- `doctor` warns about each conflict or unanswered kind change the last `sync calendar` on this machine left undecided, with both values and the commands that decide it (`calendar-conflict`, `calendar-kind-change`). The warning goes once the two sides agree. `--fix` never chooses a side. A machine that does not sync the calendar reports nothing.
- `calendar-not-compared` warns when `doctor` cannot compare what was left undecided.

### Changed

- `sync calendar` records what it leaves undecided in `sync/plans.json`. Earlier versions read the file and ignore the list. `doctor` sees an existing conflict after the next sync with this version.

## 0.10.2 - 2026-12-17

Ships Core 0.10.2; specification v0.12.0 and grammar v0.14.0 stay pinned.

### Fixed

- `sync calendar` no longer deletes an event over a schedule conflict. An Action without `@` whose event holds a block the two sides never agreed on, or one the calendar moved or resized since `@` was cleared, stays a conflict (exit 2) on every sync until you choose a side. Clearing `@` still removes an event the calendar has not changed.

## 0.10.1 - 2026-12-17

Ships Core 0.10.1; specification v0.12.0 and grammar v0.14.0 stay pinned.

### Fixed

- `sync calendar` no longer clears an Action's date when a calendar app writes a start it cannot read. A UTC time also labelled `TZID=UTC` (RFC 5545 forbids the label, but the two agree) now moves the Action; a UTC time with any other TZID, or an unreadable DTSTART or DTEND, stops sync with the file, UID and reason, and changes nothing.
- Dependencies updated to their latest compatible versions.

## 0.10.0 - 2026-12-16

Ships Core 0.10.0 and specification v0.12.0; grammar v0.14.0 stays pinned. A charter's calendar collection is named by its id, so renaming a charter never moves its calendar, closing 0.9.0's known gap.

### Changed

- **Breaking:** a charter's calendar collection is `plans/<id>/`, the id its document declares (specification v0.12.0, platform Decision 74), for the root too: `plans/next/` is gone. Renaming, moving or re-parenting a charter never moves its calendar; `rename charter` and `update charter --alias` only rewrite the collection's `displayname`. Move an existing collection by hand, once, to its charter's id; until then doctor reports it as unowned.
- A charter whose document declares no `id` has no calendar collection: `sync calendar` warns and leaves its scheduled Actions and Habits out.
- The vdirsyncer cookbook adds `metadata = ["displayname"]` and `vdirsyncer metasync`, which carry the charter's name to the remote calendar. Its rename steps are gone: nothing moves.

## 0.9.0 - 2026-12-16

Ships Core 0.9.0 with specification v0.11.0 and grammar v0.14.0 unchanged. Adds `clearhead rename charter`.

Known gap: rename moves the local calendar collection but not the remote one. Your calendar sync has to follow it; [the vdirsyncer cookbook](docs/cookbook/radicale-vdirsyncer.md#renaming-a-charter) gives the steps.

### Added

- `clearhead rename charter <charter> <new-alias>` gives a charter a new alias and renames everything carrying its name: its files or directory, its calendar collection and its subcharters', and every reference to it in live, completed and archived files. `update charter --alias` still changes only the alias.

## 0.8.0 - 2026-12-16

Ships Core 0.8.0 and specification v0.11.0; grammar v0.14.0 stays pinned. Habits now sync with the calendar both ways, and the old recurring-Plan path is gone.

### Changed

- **Breaking:** the plan commands leave the CLI (`add plan`, `update plan` and the rest); `export plans` stays. A recurring event is a Habit in `<charter>.habits.actions`.
- **Breaking:** calendar sync no longer stamps, reconciles or rolls forward recurring-Plan token lines, and `complete`, `cancel` and `update` leave recurring Plan masters alone.
- **Breaking:** a stamped occurrence takes its own dated alias (`review-2026-12-08`), not its Habit's; reach older occurrences by UUID.
- **Breaking:** a calendar kind change (a one-off made recurring, or a series made one-off) is proposed, not applied. Answer it with `--accept`, `--revert` or `--accept-all`, or at the prompt in a terminal.
- `sync calendar` leaves a recurring task, and a one-off made recurring that waits for an answer, untouched with a warning.

### Added

- Habits sync both ways: a series edit on the calendar (name, rule, description, block, exceptions) lands on the Habit, an occurrence edit on its Action, and a local occurrence edit reaches the calendar as an override.
- A recurring event made on the phone becomes a Habit.
- `clearhead apply habits` generates Habits in a calendar zone, a fixed offset, or with RDATEs.
- A series deleted on the calendar completes its Habit.
- Lint W019 reports an open Habit whose rule has run out.

### Fixed

- `clearhead apply habits` before the first `sync calendar` no longer makes that sync refuse as if the calendar were lost.
- A new event from the calendar keeps the frame it was written in (a UTC time as `Z`, a date as a date), and a floating one-off is pushed and pulled floating.
- One-off events merge their name and description both ways and keep the phone's alarm.
- `--accept` and `--revert` take an alias; a calendar write-back no longer stars every line; XDG variables apply on every OS.

### Known gaps

- An event written with a `TZID` comes in as local floating time until a written time can name its zone.
- Calendar overrides kept for archived or never-due slots are not pruned.

## 0.7.0 - 2026-12-05

Ships Core 0.7.0, specification v0.10.0 and grammar v0.14.0. Files that use `<#uuid` need this release; `clearhead lint file --fix` migrates older files.

### Changed

- **Breaking:** reference arguments take `'#prefix'` (quoted, since `#` starts a shell comment) or `urn:uuid:<uuid>`, the form for scripts. A bare argument is an alias or alias path; a bare UUID prefix fails with a hint. A UUID argument that matches nothing never falls through to name search.
- Short IDs in listings are unique prefixes of at least 4 hex digits, not 8.

### Added

- `clearhead lint file --fix` rewrites bare UUID references (W018) to `#` references.

### Fixed

- `clearhead lint file` exits 0 when it finds only warnings.
- Calendar sync no longer unschedules Actions when the plans collection is missing or empty, and no longer duplicates one-off events (Core 0.7.0).

## 0.6.0 - 2026-11-27

Ships Core 0.6.0. Specification v0.8.0 and grammar v0.13.0 stay pinned.

### Added

- `clearhead apply habits` materializes up to 100 due occurrence trees from text-authored Habits per run, skipping live and archived occurrences. `--dry-run` previews the batch; rerun if more slots are due.
- `clearhead apply habits --fast-forward <habit>` records exclusions for one Habit's due, unmaterialized slots. It reports the next future slot without creating it early and leaves the rule and existing Actions unchanged.

### Fixed

- Habit and named-template validation refuses recurrence on template steps (E002) and dependencies on ancestors (E009) before generation.

### Known gaps

- Catch-up is explicit and separate from `sync calendar`. Native Habit calendar projection, named series zones, `RDATE`, and pending calendar overrides are not included.

## 0.5.0 - 2026-11-26

Ships Core 0.5.0 and grammar v0.13.0. The declared specification and schema URLs are v0.8.0, with selected later behavior listed below.

### Migration

**`jot` requires a target and writes to its sidecar.** Replace `--charter` and implicit charter selection with `clearhead jot <reference> <text>`, or `clearhead jot charter <query> <text>` to select a charter by title. `jot` no longer creates missing charters or appends to legacy `## Log`. Existing Markdown logs are left in place; `--at` and `--no-by` let you carry their original timestamps and unattributed entries into notes deliberately.

### Added

- **Opt-in Git merge driver.** `clearhead merge-actions BASE OURS THEIRS` merges `.actions` files by UUID and writes to `OURS`. Incompatible edits get local Git conflict blocks. If a valid input has no UUID for an action, the driver falls back to Git's line merge. See the [merge tutorial](https://github.com/ClearHeadToDo-Devs/clearhead-core/blob/v0.5.0/docs/tutorials/merge-actions-with-git.md) and the optional [staged-workspace hook](https://github.com/ClearHeadToDo-Devs/clearhead-core/blob/v0.5.0/docs/tutorials/check-clearhead-before-committing.md).
- **Notes on actions, charters, and Habits.** `jot` accepts a durable UUID, short prefix, or alias, including closed and archived targets. `show notes` reads the same log; JSON projections include notes. `--by` overrides the configured name and `--no-by` omits it. `doctor --fix` relocates misplaced logs without deleting orphan notes.
- **Native Habit readers.** `.habits.actions` files load as Habit definitions, with attached template steps and recurrence diagnostics. Readers keep rules as written and do not treat steps as executable actions. Automatic Habit occurrence generation and calendar synchronization are not part of this release.
- Actions can wait on charters. A charter's `base` conditions bound the actions it holds, including those in descendant charters.

### Fixed

- Unresolved Git conflict markers produce `E010`. `doctor` names the affected lines, reads leave the quarantined file out, and writes refuse it until resolved.
- Sidecar note appends are serialized. Rewrites preserve unknown keys and keep notes ordered by timestamp.

## 0.4.0 - 2026-11-05

Implements specification v0.5.0 with grammar v0.11.1: `clearhead 0.4.0 (specification v0.5.0, grammar v0.11.1)`. The individual close and root-tree archive of v0.4.0 (platform Decisions 58 and 59) are complete. **The Habits of v0.5.0 are only partly implemented:** Core can project a Habit into the application graph, but nothing reads habits files yet, generates occurrences or syncs Habits with the calendar. Uses Core 0.4.0.

### Changed
- **Closing is a state change in place** (platform Decision 58). `complete action` and `cancel action` stamp only the named action's state and date; the line stays in the active file, its children stay open and are reported, and nothing is archived. Closing an already closed action is refused.
- **`--cascade` closes a whole tree** (platform Decision 59): the target and every open descendant. Descendants that are already closed, including cancelled ones, keep their state and date. A target closed the other way is forced (completing a cancelled action makes it completed with a new date). When the target already has the requested state and nothing below it is open, the command succeeds and changes nothing.
- **`archive` moves whole root trees.** `archive action` moves one fully closed root tree to `.completed.actions` without changing any state; a child is refused with its root named. `archive actions` sweeps every eligible tree and leaves the rest. Sidecars move with their actions.
- `--dry-run` on complete, cancel and reopen prints the transaction dry-run envelope with the files it would touch, and archive and unarchive results use the committed-move envelope, so a preview never reads as a commit.
- Transactions resolve UUIDs across the active and completed files before falling back, and an archived target is refused with the root to unarchive unless the requested outcome already holds.

### Added
- `reopen action`: sets one closed action in the active file to not started and clears its date; `--cascade` reopens its tree. The transaction operation is `reopen-action`.
- `unarchive action`: moves a whole archived root tree back to the active file, keeping states and dates; `--reopen` also reopens the root, and with `--cascade` the whole tree. With archive on save on, a tree still closed is swept back at the next save of that file, with nothing lost.

### Known gaps
- **Habits files are not read yet** (`core-habit-readers`). A `<charter>.habits.actions` file is treated as an ordinary actions file of a charter named `<charter>.habits`.
- **A line with `R:` is refused, not read.** Any file containing a recurrence reports a parse error and is never rewritten, as in 0.3.2. Grammar v0.11.1 parses `R:`, but Core has nowhere to keep the rule yet, so reading on would drop it at the next write.

### Fixed
- Cascading completion and cancellation keep closed members' history instead of overwriting their state and date.

## 0.3.2 - 2026-10-14

Source preparation for the shared dev-pod and sandbox-worker binary release. The existing cargo-dist workflow builds the archive; tagging and publication are separate facilitator steps. Core 0.3.1 is included from the local source, without requiring a crates.io publication.

### Added
- `clearhead --version` also names the grammar release it parses with: `clearhead 0.3.2 (specification v0.3.0, grammar v0.10.0)`. `:checkhealth clearhead` compares it with the editor's parser to report drift.

### Changed
- Uses Core 0.3.1, which declares specification v0.3.0; this release adds no new specification semantics.

### Fixed
- Atomic file rewrites preserve existing permissions instead of making files owner-only, and temporary replacements never grant Unix permissions absent from the original. New files on Unix use mode 0666 minus the umask, keeping shared workspaces readable.
- `orient` aggregates selected workspaces instead of reporting only the primary workspace, and warns and skips broken secondary completion files.
- Commands warn and skip stale configured workspaces at the command boundary. `doctor` preserves its dry-run contract and configured workspaces are deduplicated.
- SPARQL's default graph is a set across workspaces: shared contexts no longer duplicate union query results, while named workspace graphs remain intact.
- The gate targets the renamed `clearhead` package.

## 0.3.1 - 2026-10-06

### Changed
- The crate is named `clearhead`, for its command: `cargo binstall clearhead` or `cargo install clearhead`. It was `clearhead_cli` through 0.3.0; the library keeps that name. The release archive is `clearhead-x86_64-unknown-linux-gnu.tar.xz`.

## 0.3.0 - 2026-10-06

The first release with prebuilt binaries: an x86_64 Linux archive holding `clearhead` and `clearhead-lsp`, installable with `cargo binstall clearhead_cli` or from the GitHub release. It includes every dated entry below since 0.2.1 (2025-12-24). A build without the query engine is a source build: `cargo install clearhead_cli --no-default-features`.

### Added
- `clearhead --version` names the specification release it implements: `clearhead 0.3.0 (specification v0.2.0)` (platform Decision 54).

### Changed
- The grammar comes from crates.io (`tree-sitter-actions` 0.10.0), as for any consumer.

## 2026-10-04

### Changed
- **Queries read the application graph** (platform Decision 53). The SPARQL dataset, `export workspace` and every `--format json-ld` read are Core's `app:` projection with derived instants in the local zone; the `ws:` snapshot layer is gone. Every built-in query is rewritten in `app:` terms; a saved query written against v4 must be rewritten too (`query raw --where` declares `app:`).
- Index and tree rows carry `data_root` (absolute) instead of `charter_root`, and `source_file` is `app:file`, relative to it (`charters/next.actions`). `scheduled_at` and `due_date` are as written; the views filter and sort on `app:plannedFrom` and `app:lateFrom`, the effective deadline, so an inherited deadline counts.
- `?END_OF_TODAY` and `?END_OF_WEEK` end at the viewer's local midnight, not UTC's.
- `overdue-tasks` means late: past `app:lateFrom`, not past the deadline's first instant.

### Removed
- The built-in queries `all-plans`, `all-plans-simple` and `plans-with-contexts`, and `read plans --format json-ld` (which now fails with the reason): the application graph does not define recurrence yet. `read plans` lists plans as before.

## 2026-01-25

### Added
- **V4 Domain Model (`domain.rs`):** New module with CCO-aligned structs that separate task definition from execution:
- `Plan` - information content (cco:Plan) - holds name, description, priority, contexts, and hierarchy (with schedule metadata sourced from `.ics`)
  - `PlannedAct` - occurrence (cco:PlannedAct) - holds phase, scheduled time, completion time
  - `ActPhase` - lifecycle state enum (NotStarted, InProgress, Completed, Blocked, Cancelled)
  - `DomainModel` - container with `from_actions()` conversion from ActionList
  - This implements the BFO insight: Plans are continuants (persist), PlannedActs are occurrents (unfold in time)

- **V4 Graph Loading (`graph.rs`):** New functions for loading domain model into Oxigraph with v4 ontology:
  - `load_domain_model(&store, &model)` - inserts Plans and PlannedActs as separate RDF entities
  - `insert_plan()` / `insert_planned_act()` - v4 predicates with CCO types
  - Uses `https://clearhead.us/vocab/actions/v4#` namespace

### Changed
- **Renamed `sql.rs` → `graph.rs`:** Better reflects that this is RDF/SPARQL graph operations, not SQL.
  - Legacy alias `pub use graph as sql` preserved for compatibility during migration.

- **Fixed Deprecated Oxigraph APIs:**
  - `Subject` → `NamedOrBlankNode`
  - `store.query()` → `SparqlEvaluator::new().parse_query().on_store().execute()`
  - Removed unnecessary `mut` on closures

- **Refactored Tree-sitter Parsing (`entities.rs`, `treesitter.rs`):** Cleaner helper functions reduce boilerplate:
  - `get_prefixed_text(node, source, prefix)` - strips prefix char and trims
  - `SourceRange::from_node(node)` - extract range from any node
  - `parse_date_field()`, `parse_duration_field()` - focused helpers
  - Metadata parsing loop reduced from ~180 lines to ~65 lines

### Architecture Note
The data flow is now:
```
.actions file → Parse Tree → ActionList → DomainModel → Oxigraph (v4)
                                       ↘ (v3 legacy path still works)
```

---

## Roadmap: CRUD Operations

The following work remains to enable full Create/Read/Update/Delete operations via the CLI:

### 1. Create (Add new actions)
- [ ] **`add` command**: Add new action to a file
  - Parse existing file → ActionList
  - Create new Action with provided name/metadata
  - Append to list (or insert at position)
  - Write back to file using formatter
- [ ] **Interactive mode**: Prompt for name, priority, contexts, etc.
- [ ] **Stdin support**: `echo "Buy milk" | clearhead add --file inbox.actions`

### 2. Read (Already mostly complete)
- [x] `read` command reads workspace or specific files
- [x] Multiple output formats (actions, json, xml, table)
- [ ] **Query by Plan vs PlannedAct**: Extend SPARQL queries to use v4 model
- [ ] **Fix failing integration tests**: The `build_where_query()` generates malformed SPARQL

### 3. Update (Modify existing actions)
- [ ] **`update` command**: Modify action by ID
  - `clearhead update <uuid> --state completed`
  - `clearhead update <uuid> --priority 1 --context work`
- [ ] **Surgical file edits**: Use source ranges from `ParsedDocument.source_map` to edit in-place
  - Avoids full reparse/reformat cycle
  - Preserves user formatting where possible
- [ ] **Batch updates**: Update multiple actions matching a query
  - `clearhead update --where "state = 'not_started'" --state in_progress`

### 4. Delete (Remove actions)
- [ ] **`delete` command**: Remove action by ID
  - `clearhead delete <uuid>`
  - Use source ranges for surgical removal
- [ ] **Archive vs Delete**: Option to move to archive file instead of permanent delete
- [ ] **Cascade option**: Delete action and all children

### 5. Supporting Infrastructure
- [ ] **File write-back**: Safe atomic writes (write to temp, rename)
- [ ] **Conflict detection**: Check file hasn't changed since read (mtime or hash)
- [ ] **Undo/history**: Integration with events.rs for operation logging
- [ ] **CRDT sync**: Use crdt.rs for multi-device merge after local edits

### 6. Graph/Query Improvements
- [ ] **Migrate queries to v4**: Update `query_actions()` to query Plans/PlannedActs
- [ ] **Fix `build_where_query()`**: Current SPARQL template has formatting issues
- [ ] **Query by phase**: `clearhead read --phase completed`
- [ ] **Query by plan hierarchy**: Find all acts under a plan subtree

---

## 2026-01-17

### Changed
- **Workspace-First Read Command:** The `read` command now reads ALL `.actions` files from the workspace by default, enabling cross-file queries.
  - `read` (no args) - reads entire workspace
  - `read file <path>` - reads specific file
  - `read stdio` - reads from stdin
  - This is a **breaking change** from the previous behavior where `read` defaulted to `inbox.actions`.

### Added
- **Workspace Discovery:** New `workspace` module that recursively discovers all `.actions` files in the data directory.
  - Skips hidden directories (like `.clearhead`)
  - Infers project names from directory structure (e.g., `work/next.actions` → project "work")
- **Cross-File SQL Queries:** SQL schema now includes `file_path` and `project` columns for filtering across files.
  - `--where "project = 'work'"` - filter by inferred project name
  - `--where "file_path LIKE '%inbox%'"` - filter by source file path
- **Source Tracking:** Actions loaded from workspace retain their source file metadata for accurate cross-file queries.

### Removed
- **SQL flags on file/stdio subcommands:** The `--where` and `--sql` flags are now only available for workspace-wide reads. This simplifies the interface:
  - Workspace reads = query the database (SQL supported)
  - File/stdio reads = parse input (no SQL, just format conversion)

## 2026-01-03

### Changed
- **Formatter Now Handles All Horizontal Spacing:** Updated `format_as_actions_basic()` to add spec-compliant spacing when serializing from IR to `.actions` format.
  - Space after state brackets: `[x] Task` not `[x]Task`
  - Space before all metadata tokens: `Task $ Desc !1` not `Task$Desc!1`
  - Space after description icon only: `$ Description` not `$Description`
  - No space after value icons: `!1`, `*Story`, `+Work`, etc.
  - This change makes the formatter fully compliant with `formatting_specification.md` v1.1.0.

- **Topiary Temporarily Disabled:** Disabled `format_with_topiary()` in the main formatting pipeline because Topiary was stripping the horizontal spacing we're adding.
  - Root cause: Tree-sitter grammar uses `extras: [/\s/]` which makes whitespace invisible to the AST.
  - Topiary cannot preserve or control horizontal spacing due to this grammar limitation.
  - Our IR-based formatter now handles both horizontal and vertical spacing directly.
  - Note: `format_with_topiary()` still exists and is used by LSP (see "Known Issues" below).

### Fixed
- **Formatter Now Normalizes Spacing:** Badly spaced input like `[x]Task$desc!1*Story` now correctly formats to `[x] Task $ desc !1 *Story #<uuid>`.
- **Updated Integration Test:** Fixed `test_actions_with_hierarchy` to expect properly spaced output (with space after state, no space after child markers).

### Known Issues & Decisions Needed

#### 1. Formatting Strategy: Topiary Adoption
- **Decision:** Topiary is now the sole engine for `.actions` file formatting.
- **Change:** Replaced the custom `format_as_actions_basic()` implementation with `format_with_topiary()`.
- **Impact:**
    - Vertical spacing is strictly enforced by the Topiary query (`actions.scm`).
    - Horizontal spacing and indentation are currently flat (whitespace stripped) due to Topiary grammar limitations (`extras`).
    - `List` style support is effectively removed; output is always "Compact" style (metadata on same line).
    - `IndentStyle` and `IndentWidth` settings are currently ignored by the formatter.


#### 2. LSP Formatting is Broken
**Current State:**
- `src/lsp.rs:426` still calls `format_with_topiary(&doc.text, &config)` directly
- This means LSP format command strips horizontal spacing
- LSP is not using the new spec-compliant formatter

**Decision Needed:**
- [ ] Fix LSP to use IR-based formatter
  - Parse text → ActionList IR → format_as_actions() → formatted text
  - Or create a new `format_text()` helper that does this pipeline
  - Benefits: LSP formatting would actually work correctly

#### 3. List Mode Not Implemented
**Current State:**
- `FormatConfig` has a `style: FormatStyle` field with `Compact` and `List` variants
- List mode is supposed to put metadata on separate indented lines
- Currently, both modes produce identical output (compact format)
- Topiary query never implemented list mode correctly

**Decision Needed:**
- [ ] Implement list mode in `format_as_actions_basic()`
  - Check `config.style` and format accordingly
  - Compact: `[x] Task $ Desc !1 *Story`
  - List:
    ```
    [x] Task
        $ Desc
        !1
        *Story
    ```
  - Would require modifying the serialization logic to add newlines and indentation

- [ ] Or remove list mode entirely if not needed
  - Remove `FormatStyle` enum
  - Simplify `FormatConfig` to just `indent_width` and `include_id`
  - Update specs to only define compact mode

## 2026-01-01

### Added
- **Topiary Formatting Integration:** Integrated Topiary as the official formatter for `.actions` files, implementing a "cargo fmt" equivalent.
  - Added `topiary-core` and `topiary-tree-sitter-facade` dependencies.
  - Created `queries/actions/topiary.scm` query file defining formatting rules (currently implements compact mode).
  - Added `FormatConfig` with `style` (Compact/List), `indent_width`, and `include_id` options.
  - **New `format` command:** Pure formatting without UUID modification. Preserves existing UUIDs, applies spacing rules.
  - Created comprehensive snapshot tests in `tests/formatting.rs` for both formatting modes.
  - Note: List mode infrastructure exists but currently produces same output as compact. Indentation scoping in Topiary query needed for full list mode support.

### Changed
- **Separated `format` and `normalize` commands:** Clarified conceptual distinction between formatting (cosmetic) and normalization (data integrity).
  - `format`: Formats `.actions` files with proper spacing, preserves existing UUIDs (doesn't add new ones).
  - `normalize`: Ensures all actions have UUIDs, formats by default (use `--no-format` to skip formatting).
- **Grammar Improvements:** Refactored `tree-sitter-actions` grammar to improve formatter compatibility.
  - Made `priority_level` and `story_name` into named node types (previously anonymous regex nodes).
  - This enables Topiary to preserve priority numbers and story names during formatting.

### Fixed
- **UUID Side-Effect Control:** Added `include_id: bool` field to `FormatConfig` to control UUID output.
  - Parser auto-generates UUIDs for all actions (useful for normal pipeline).
  - Formatter can now omit UUIDs via `include_id: false` (useful for testing stable output).
  - This eliminates the need for UUID redaction in snapshot tests.

## 2025-12-30

### Added
- **Automerge Integration:** Added `automerge` and `autosurgeon` dependencies to enable CRDT-based state synchronization.
- **Sync Utilities:** Created `src/sync_utils.rs` with helpers (`reconcile_date`, `hydrate_date`) to handle `chrono::DateTime` conversion for Automerge.
- **Snapshot Testing:** Implemented a rigorous test harness using `insta` and RON (Rusty Object Notation).
  - Tests now automatically generate/verify snapshots for all examples provided by `tree-sitter-actions`.
  - Added "Golden Data" files in `tests/snapshots/` to serve as the source of truth for the IR.
- **LSP Scaffolding:** Added `tower-lsp` and `tokio` dependencies.
  - Implemented `src/lsp.rs` with a basic Language Server loop.
  - Added `Lsp` command to the CLI, running on an isolated local Tokio runtime to preserve the synchronous nature of other CLI commands.
  - **Surgical Hydration:** Implemented the first LSP feature: a `Code Action` that detects actions missing an ID and surgically injects a `#uuid` (UUIDv7) without rewriting the rest of the file.

### Changed
- **Architecture:** Formalized the "Action-centric" Hub-and-Spoke model. The `Action` struct is now the primary Intermediate Representation (IR) for all sync and query operations.
- **Entities:**
  - `Action` struct now derives `Reconcile` and `Hydrate` for seamless Automerge sync.
  - Changed `priority` field from `usize` to `u32` for better compatibility with Automerge types.
  - Flattened `do_date_time` and `do_duration` fields in the `Action` struct (and Schema) to better match the flat-file format and simplfy sync logic.
- **Schema:** Updated `tree-sitter-actions/schema/actions.schema.json`:
  - Added `parent_id` to the allowed properties (supporting the Adjacency List model).
  - Flattened the `doDate` object properties into top-level fields (`doDateTime`, `doDuration`).
- **SQL:** Updated `src/sql.rs` to handle `priority` as `u32`.

### Fixed
- **JSON Validation:** Fixed regression where the CLI's JSON output (flat list) conflicted with the previous Schema expectation (nested tree). The Schema was updated to match the implementation.
