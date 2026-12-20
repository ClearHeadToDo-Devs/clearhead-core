# How calendar sync works

A map of ClearHead's calendar sync for people changing it. What sync must do is
in the specifications (`ics_schedule_spec.md`, `process.md` § Plans and §
Habits); this page says how the code does it. "Platform Decision" means
`docs/DECISIONS.md` in the platform repository; "Core Decision" means this
repository's.

## The picture

```
 phone / khal ⇄ CalDAV server ⇄ vdirsyncer ⇄  plans/<id>/*.ics        ⇄  clearhead sync calendar  ⇄  charters/*.actions
                (outside ClearHead)            (the "plans vdir")          (three-way merge)            *.habits.actions
                                                                                    │                        sidecars .<charter>.json
                                                                                    └── sync/plans.json (merge bases)
```

ClearHead never talks to a server. It reconciles two local copies of the same
things, the `.ics` files in the plans vdir and the workspace text, and
vdirsyncer moves the `.ics` files to and from the phone.

## Two kinds of calendar resource

Habits and Actions mirror calendar events (platform Decision 64):

| Resource | Workspace side | Identity | Code |
| --- | --- | --- | --- |
| **One-off event** | a scheduled Action (its `@` block) | UID = the Action's UUID, or a foreign UID linked through the store's `uid` field | `plan_one_off_sync` (reconcile.rs) |
| **Recurring event** (VEVENT with RRULE) and its RECURRENCE-ID overrides | a Habit line in `<charter>.habits.actions`; each override ↔ one occurrence Action | UID = the Habit's UUID, or a foreign UID in the sidecar's `habits.<id>.uid`; an occurrence is (Habit UUID, original slot) | `habit_projection.rs` (find, export), `habit_series.rs` (merge) |

## Two operations, never one

- **`clearhead sync calendar`** merges fields between `.ics` and text. It
  never creates Habit occurrences.
- **`clearhead apply habits`** (catch-up) creates an occurrence Action for every
  arrived slot of every open Habit, in bounded batches, and reports a backlog.
  `--fast-forward <habit>` skips due slots by recording EXDATEs. Separate on
  purpose: Core Decision 8.

Catch-up reads only local facts: the Habit's `R:` and `@`, plus the series zone,
EXDATE and RDATE the calendar recorded in the sidecar. `HabitSchedule`
(`domain/habit_recurrence.rs`) expands them in the series frame (DATE,
floating, offset or IANA zone, with the spec's DST rules), and
`habit_stamp/` stamps each slot's template tree.

## One sync run, in order

The CLI's `prepare_calendar_sync` (`clearhead-cli/src/filesystem/calendar.rs`)
drives a run; Core decides each step:

1. **Observe.** Inventory the workspace and plans vdir, read every `.ics`, load
   the workspace and the store. A store with history but an empty vdir refuses
   (a lost calendar must not delete work) unless `--force-delete`.
2. **Adopt and match Habits.** A recurring event that no Habit claims and that
   was never synced becomes a new Habit (`adopt_series`, `habit_adoption.rs`):
   a new UUID, its UID kept in the sidecar, its fields written as the Habit
   line and sidecar facts. `plan_habit_exports` then matches each Habit to its
   resource by UID, plans creation of missing ones, and reads each series and
   its overrides into `HabitSeriesInput`. An adopted series agrees on every
   field, so the merge only records its bases. A Habit whose series was
   synced (it has a merge base for its rule) and is now gone was deleted on
   the calendar: it is completed (`HabitClosure`), its occurrences stay
   open, and its bases and waiting moves are cleared, so reopening it
   publishes it again (`forget_waiting_moves`). A Habit a kind change ends
   drops its waiting moves the same way.
3. **Link one-offs.** Each one-off `.ics` either matches the Action linked to
   it or is a new event: it gets a new Action UUID and is imported into its
   charter (`SyncImport`). A linked Action whose event vanished unlinks here;
   one whose `@` was removed unlinks after step 4, because the merge decides
   whether the calendar agreed to that.
4. **Plan.** `plan_one_off_sync` and `HabitSeriesInput::plan` give each field a
   `Reconcile` outcome (below), collected in one `SyncReport`. `--conflict`
   choices, then the terminal prompt's, resolve conflicts here.
5. **Prepare.** `prepare_sync` (reconcile.rs) turns the report into one
   `EffectBatch`: text edits, `.ics` writes, sidecar and store updates. Habit
   work goes through `HabitSeriesInput::prepare`.
6. **Deliver.** The CLI checks nothing changed since step 1, then writes the
   batch. `--dry-run` stops after step 5.

## Kind changes

An event that gains or loses its recurrence changes kind, and `process.md`
(Kind changes and identity) forbids applying that silently. Adoption
(`habit_adoption.rs`) detects both directions: a recurring event whose UID a
linked one-off Action owns, and a Habit's event whose master lost its RRULE.
`kind_change.rs` builds the proposal: the entity and id, the direction, the
resulting block, and the effects (children or template steps, Actions waiting
on it, state, priority, contexts, and a Habit's open occurrences). Unanswered,
it is deferred: the one-off's resource is held (its Action stays linked and
scheduled), the Habit's series is not merged, the proposal is printed, and sync
exits 2 as for a conflict. Everything else syncs in the same run.

Answers (`--accept <ref>`, `--revert <ref>`, repeatable, and `--accept-all`)
are resolved against the proposals in `KindAnswers::resolve`; a reference that
names no proposal stops the run. `--accept-all` accepts every proposal no
answer names, in both directions.

In a terminal (stdin and stdout both, `std::io::IsTerminal`) and without
`--dry-run`, `sync calendar` first runs the dry-run planner with the flags'
answers, then prints each proposal still unanswered and asks accept, revert or
defer (`cli/kind_prompt.rs`). The answers join the flags' as `#<id>`
references, and the sync runs as if they had been typed as flags. A blank line
or the end of input defers; anything else asks again. Off a terminal nothing
asks: unanswered proposals are deferred, listed and exit 2, as before.

One-off → recurring:

- **Accept** (`convert` in `habit_adoption.rs`) moves the Action's line and
  subtree to the habits file as the Habit and its template, keeping the UUID,
  through the same `adopt` that takes in new phone series, so the sidecar
  facts (`uid`, `frame`, exceptions) and merge bases are written the same way
  and the next sync is idle. The Action leaves its actions file, sidecar and
  one-off merge bases (`KindConversion`, applied in `prepare_sync`). The
  Habit's first occurrence takes its place in the same write, even when its
  slot has not arrived (`stamp_first`): the first slot no EXDATE excludes,
  stamped by `stamp_occurrence` with the Habit's template (a named one read
  by the host) and the calendar's edit for that slot, with the sidecar lineage
  and merge bases catch-up records. Actions that waited on the one-off wait on
  that occurrence (waiting on a Habit would wait for the whole series to end),
  so doctor finds nothing dangling. Later slots stay with `apply habits`,
  which skips the slot because its occurrence exists. A child with its own
  calendar event refuses the accept.
  Telemetry records `converted_to_habit`.
- **Revert** rewrites the event from the linked Action through the one-off
  mirror writer, with its recurrence and overrides removed. Nothing changes
  locally.

Recurring → one-off (`end_habit` and `revert_to_habit` in `kind_change.rs`):

- **Accept** ends the Habit. With open occurrences, the Habit is completed:
  `[x]` with today's `%` date, patched into its row in the habits file
  (`end_text` in `habit_series.rs`), since `[x]` stops generation and the
  Habit was converted, not abandoned. The newest open occurrence keeps its id
  and becomes the one-off: its sidecar lineage gives way to a Plan link to the
  event's UID, and its block is the event's, written in the occurrence's own
  zone and precision as a one-off pull writes it. The proposal shows that
  block beside the occurrence's current one, because a client may leave the
  single event at the series start. Older open occurrences stay open. With no
  open occurrence, the Habit row and its template move to the actions file as
  the one-off and its children, keeping their UUIDs, and the Habit's sidecar
  facts go. Either way the Habit's merge bases are cleared and the one-off
  path takes the event in the same run (a completed Habit no longer claims an
  event a one-off links, in `plan_habit_exports`), so the next sync is idle.
- **Revert** rewrites the event's master as the Habit's series through the
  Habit master writer (recurrence, block, exceptions, name, description),
  keeping its UID, other properties and the resource's other components.
  Nothing changes locally. A waiting move (a pending occurrence override) the
  client dropped with the recurrence is put back from the sidecar, matched by
  the slot it names (`restore_waiting_moves`), so the series is as it was at
  the last sync (Decision 56). Overrides of occurrences already generated are
  not restored; how clients treat them is open (=unrecur-series-test).

## The merge rule

Every field reconciles on its own against the **merge base**, the value both
sides last agreed on, kept in `sync/plans.json` per native UUID and field:

| Workspace vs base | Calendar vs base | Outcome |
| --- | --- | --- |
| same | same | `NoOp` |
| changed | same | `TakeAction` (push) |
| same | changed | `TakeCalendar` (pull) |
| changed | changed, equal | `Converged` |
| changed | changed, different | `Conflict`; nothing written for that field |
| no base | | equal values converge, different values conflict |

`stamp_agreed` advances a base only on an agreed outcome, so a conflict keeps
asking. One field's conflict does not block another field's safe change.
The `@` block's start and end merge separately while both sides have one. An
Action without `@` has dropped the whole block, so there the pair merges as one
value (`reconcile_block`): the event is removed only when the calendar still
holds the block both sides last agreed on. With no base, or a block the calendar
moved or resized since, the two conflict and the event stays until someone
chooses a side.
An occurrence with no override is compared against its base, not against the
series: series edits never reach existing occurrences (`process.md` § Habits).
A local edit to such an occurrence creates its override.

Calendar-editable fields: name, description, the `@` block, recurrence and
exceptions. State, priority, contexts, hierarchy, dependencies and `:`
windows stay local (`ics_schedule_spec.md` § Field authority).

A person settles a conflict with `--conflict action|calendar`, for every
conflict or for one with `--action <ref>`. In a terminal and without
`--dry-run`, after the kind-change questions, `sync calendar` shows each
conflict still open, from `SyncReport::conflict_decisions` (the data doctor
reports), and asks keep here, take the calendar's, or defer
(`cli/conflict_prompt.rs`). Each answer becomes a choice scoped to that item in
`CalendarSyncOptions::conflicts`, applied after `--conflict`. A blank line or
the end of input defers. Off a terminal nothing asks, so a timer or script
never stops to wait for an answer.

## Where state lives

| File | Holds | If lost |
| --- | --- | --- |
| `plans/<id>/*.ics`, one collection per charter, named by its id | the calendar side | restored by the phone through vdirsyncer |
| `charters/*.actions`, `*.habits.actions` | the workspace side | it is the work |
| `charters/.<charter>.json` sidecar | durable links: a one-off's link, occurrence lineage, and per Habit its `uid`, `frame`, `exdate`, `rdate`, `pending_overrides` | identities and calendar-only facts are lost |
| `sync/plans.json` | merge bases, and the ids the last sync left undecided; local to the machine that syncs | reconstructible: the next sync sees no bases and converges or conflicts |

A pending override is a phone edit to a Habit slot not yet materialized; it
waits in the sidecar and applies when catch-up stamps that slot.

## What doctor reports

Each sync records in `sync/plans.json` the Actions and Habits it left undecided: a
field conflict or a deferred kind change. `doctor` runs the dry-run planner only
when that list is not empty, and warns about each listed item that is still
undecided, with both values and the commands that decide it
(`calendar/undecided.rs`). The list is what makes the warning safe: merge bases
are local (platform Decision 76), so on a machine that does not sync every edit
waiting for the next sync would look like a conflict.

`calendar-conflict` and `calendar-kind-change` findings also carry a `decision`
in `doctor --json`, so a client decides from data, never from the message
(platform Decision 60):

```json
"decision": {
  "id": "<uuid of the Action or Habit>",
  "name": "Buy soap",
  "fields": [{ "field": "priority", "here": 3, "calendar": 1 }],
  "choices": [
    { "choice": "action", "command": ["clearhead", "sync", "calendar", "--conflict", "action", "--action", "#<uuid>"] },
    { "choice": "calendar", "command": ["clearhead", "sync", "calendar", "--conflict", "calendar", "--action", "#<uuid>"] }
  ]
}
```

A value keeps its type (times in RFC 3339, `null` for none, a Habit's block as
`{planned, frame}`), and a kind change is the field `kind` with the choices
`accept` and `revert`. Each `command` is an argv, run without a shell. Only
conflicting fields are listed, without their merge base. The rest of doctor's
JSON has no schema yet.

## Writing `.ics`

Core Decision 9: a write keeps meaning, not bytes. A write parses the resource
with icalendar, edits the component, and writes it with `ics_write::write`:
Core escapes TEXT and quotes parameters, because the library's typed formatter
would add DTSTAMP to alarms and zones.

## Glossary

- **Master / override**: a recurring event's base component / a same-UID
  component with RECURRENCE-ID changing one occurrence.
- **Slot / slot key**: an occurrence's original time and its canonical string
  (`D:`, `F:`, `U:`), the occurrence's identity whatever its current time.
- **Lineage**: an occurrence Action's link to (Habit, slot), kept on the Action.
- **Series frame**: the time form a series is written in (DATE, floating,
  UTC offset or IANA zone); slots expand and key in it.
- **Merge base**: the last value both sides agreed on, per field.
