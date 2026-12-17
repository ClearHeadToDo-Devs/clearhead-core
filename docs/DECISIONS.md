# ClearHead Core decisions

Decisions that only this repository's code must honor. Decisions that span
repositories (the specification, repository topology, shared tooling) live in
the platform's `docs/DECISIONS.md`. Each entry states the choice, the
alternatives rejected, and the trade-off accepted.

---

## Decision 10: A Calendar Time ClearHead Cannot Read Is Refused, Not Dropped

Decided by Darrion on 2026-12-17, after a phone calendar app moved an event
and wrote `DTSTART;TZID=UTC:20261223T080000Z`. RFC 5545 3.3.5 forbids a
TZID on a UTC time, `icalendar` read the start as absent, and sync cleared
the Action's date. "if the default is utc... we just need to watch out for it".

- **A UTC time whose TZID names UTC reads as UTC.** `TZID=UTC` (or
  `Etc/UTC`) and the `Z` agree, so nothing is guessed. sabre/vobject, the
  parser behind Nextcloud and Baïkal, does the same.
- **Any other TZID on a UTC time is refused.** The two parts contradict each
  other; ClearHead does not pick one.
- **A DTSTART or DTEND that is present but unreadable is a parse error**, as
  is one naming a zone ClearHead cannot resolve. Sync stops with the file, the
  UID and the reason, and changes nothing; doctor reports the file. It never
  reads as "no start", which unschedules the Action, or "no end".

**Alternatives rejected:** reading every `Z` time as UTC whatever its TZID
(guesses when the parts disagree); special handling for the app that wrote it
(the rule follows the spec's own two parts, not a client).

**Trade-off:** one unreadable resource stops the whole sync until it is fixed
on the calendar side. Holding just that resource and syncing the rest is a
later step.

---

## Decision 9: Calendar Writes Keep Meaning, Not Bytes

Decided by Darrion on 2026-11-28. When sync edits a calendar resource it may
re-serialize it through `icalendar`: properties, parameters, components and
values must keep their meaning, but folding, property order and other
spelling may change. A server that needs byte-for-byte stability to stay
consistent is a bad server, and we do not contort the writer for it.

**Alternative rejected:** patching `.ics` text by byte range to keep
untouched lines identical, as the first Habit series merge did (cbe81cb).

**Trade-off:** a re-serialized resource differs from what the calendar
client wrote, so a resource is written only when sync changes its meaning;
unchanged resources stay untouched.

---

## Decision 8: Expose Habit Catch-Up Separately from Calendar Sync

`clearhead apply habits` materializes due native Habit trees without needing a
calendar. Calendar sync is the higher-level operation; the first delivery does
not make catch-up an implicit side effect of sync, reads, or unrelated writes.

**Trade-off:** the user must explicitly rerun the command when it reports a
backlog, but can preview and use it without involving a calendar.

`apply habits --fast-forward <habit>` explicitly skips one Habit's due,
unmaterialized slots. Record exclusions for those specific slots rather than
moving the recurrence anchor or keeping a cutoff. The next future slot is
shown, not materialized early; existing occurrences and the rule are unchanged.
An edited rule can still introduce earlier slots that were never excluded.

---

## Decision 7: Keep Authored Aliases When Stamping Habits

Decided by Darrion: generated occurrences and steps keep the aliases written on
the Habit and its template. Core does not add a slot suffix or silently prefer a
template alias over an equally strong workspace match.

**Trade-off:** repeats can make a bare alias ambiguous. The usual predecessor
warning applies. Archive finished trees or rename unused aliases to tidy the
workspace; for a wait on a specific template step, use its persisted UUID. The
stamper rewrites that UUID to the corresponding step in each occurrence.

---

## Decision 6: Fall Back to a Line Merge Without Stable Action IDs

Decided by Darrion: if an otherwise valid input has an action without a UUID,
fall back to Git's line merge for that file. Missing IDs are lint findings,
not a reason to block every merge. The driver neither guesses identity nor
stamps one. Invalid or duplicate UUIDs are not eligible for fallback.

**Trade-off:** Git can still conflict on different fields of one action.
ClearHead checks the result before writing; a conflict whose markers would
be read as description text must be resolved manually.

---

## Decision 5: Mark Only the Conflicting Region of an `.actions` Merge

Decided by Darrion on 2026-11-26. Use Git markers around the smallest
region of whole actions that contains the conflict. Keep unrelated merged
edits outside the markers. If a field conflicts, each alternative includes
the other fields' clean edits so choosing a side does not undo them. A
structural conflict may need a larger region so both choices can preserve
nesting and action identity.

**Alternative rejected:** placing entire file versions in every conflict.
A local block makes the disagreement easier to find and resolve, at the cost
of checking that the surrounding actions still make sense with either choice.

---

## Decision 4: Stay on chrono; jiff Waits on the Calendar Crates

Decided by Darrion on 2026-11-17. Core keeps chrono rather than moving to
jiff. `rrule` 0.14 and `icalendar` 0.17 depend on chrono and chrono-tz
non-optionally and expose chrono types, so jiff would not remove chrono: it
would add a second datetime library and a conversion layer in
`workspace/calendar`. The gain is small: jiff's `Disambiguation::Compatible`
would replace the hand-rolled RFC 5545 rule in `domain/time.rs::resolve_local`,
and its bundled zones would replace chrono-tz. Chrono spans 52 files.

Revisit when chrono itself causes a bug, when Core takes over recurrence
expansion from `rrule`, or when `rrule` and `icalendar` support jiff.

---

## Decision 3: Single Closure in Place; Explicit Cascades Force Their Target

Decided by Darrion on 2026-11-02 (platform Decisions 58 and 59). This amends
Decision 2: **single** complete/cancel still reject a closed target, but an
explicit `--cascade` forces its target to the requested terminal state. A target
already in that state keeps its date; an oppositely closed target receives the
new state and date. Every open descendant closes, including below closed
members; closed descendants keep their factual states and dates. Cancel mirrors
complete. An empty expansion succeeds without writing.

Close and reopen change only the selected active line. Reopen clears its date;
`reopen --cascade` reopens all closed members and preserves open members.
Transactions fold these single operations, including `reopen-action`, in order.
The shared close resolves occurrences only on the open-to-closed transition:
state, deviation, frozen Plan link in the line's sidecar, and next token commit
together. Forcing a closed target closed never resolves again; reopen does not
undo a deviation. Update rejects closed active lines in either delivery path.
(2026-12-14: occurrence resolution left close with the old recurring-Plan path;
close now commits only the line's own state. Habit occurrences are plain lines.)

Archive and unarchive alone move whole root trees and their sidecar entries,
without changing states or dates. A single archive requires a fully closed tree;
the sweep skips ineligible roots. Both forms refuse a child and name its root.
Reopen refuses archived lines and points to `unarchive` and the root.
`unarchive --reopen` reopens just the root; adding `--cascade` reopens closed
members too. `--cascade` alone is a usage error. Charter archival sweeps eligible
trees into completed history first, and orient reads both active and completed
closures. Neovim archive-on-save is not changed: a plain unarchive of a still
closed tree is swept back on save.

**Alternatives rejected:** implicit subtree closure; making a cascade silently
ignore an oppositely closed target; erasing descendants' historical closure
facts; treating an archived child as a detached new root.

**Trade-off:** a closed line may remain under an open root indefinitely. W002
and W003 remain warnings. Explicit storage moves and an optional reopen make
the behavior composable without adding hidden sweep-exemption state.

## Decision 2: Explicit Cascade Closure Preserves Existing Closures

Decided by Darrion on 2026-11-01: “if i complete in a casacding fashion any
existing closures or cancells stay so if a chid has a closed state dont overwrite
it.” This extends cancellation's history-preservation rule to completion.

An explicitly requested completion or cancellation cascade closes only open
members. Already completed or cancelled members retain both their state and
`completed_at`, including an absent timestamp. Traversal still reaches open
members below terminal descendants, and archival retains the subtree's internal
parent links. A terminal target in the active file is rejected as `AlreadyClosed`
by ordinary verbs and transactions alike, rather than restamping its subtree.
The terminal-target guard is shared by both paths.

`specifications/process.md`, “On Closure” and “On Child Actions”, separates
closure from archival, keeps states independently asserted, and permits an
explicit reviewed batch transition. Preserving an existing closure within that
batch does not change the specification; no implicit cascade is introduced.
Reopen behavior was not decided here; Decision 3 supersedes that behavior and
amends the terminal-target rule specifically for explicit cascades.

**Alternative rejected:** replacing all descendant states and timestamps with
those of the new cascade, which erases factual completion and cancellation
history.

**Trade-off:** an archived subtree can contain both completed and cancelled
members, and missing historical timestamps stay missing rather than acquiring
an invented closure time.

## Decision 1: Ephemeral Identity Never Leaves the Process

Platform Decision 40 gives a charter with no declared id an ephemeral id,
supplied by the delivery shell on each load. That id is an in-memory join key
only. No output surface emits it, because anything outside the process that
sees it will take it for the real one:

- canonical JSON omits `id` (the specification's `charters.schema.json` makes it
  optional for this reason);
- `--format ids` skips the charter;
- RDF output (JSON-LD reads, `export`, `query`) represents the charter as a
  blank node, RDF's own term for a thing with no stable identity;
- human views (`show`, `read charters`, `orient`) omit the
  id or say it is not declared.

The rule is applied from `CharterIdSource`, recorded once at load; no surface
re-derives it from the document.

**Alternatives rejected:** stamping the id on read (reads become writes: a
`read` produces a git diff, the LSP rewrites a buffer being edited, and two
concurrent readers mint conflicting ids; a load would return effects, breaking
the pure core); deriving a stable id from the path (forbidden by the
specification's Concept Identity rules); emitting the id with an `ephemeral`
flag (consumers ignore the flag and persist the id anyway).

**Trade-off:** exported data cannot reference an id-less charter unless it has
an alias, since `parent` and an action's `charter` accept only an alias or a
UUID. That gap is deliberate pressure toward `normalize`, which stamps a
durable id.
