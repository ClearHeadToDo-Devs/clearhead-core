# Compose ClearHead with Radicale and vdirsyncer

This recipe connects a ClearHead workspace to CalDAV while keeping the integration server-agnostic.

[Platform Decision 64](https://github.com/ClearHeadToDo-Devs/platform/blob/main/docs/DECISIONS.md#decision-64-habits-and-actions-mirror-calendar-events-plan-goes)
defines the destination: one-off events mirror Actions, recurring series mirror Habits, and calendar-side
title and schedule edits return to their native owner. Some releases still expose the legacy `Plan` commands
and schedule-only VEVENT reconciliation described below. The executable rehearsal distinguishes those
remaining implementation gaps from a working deployment; do not enable the timer just because transport works.

- ClearHead owns `.actions` files and reads/writes the workspace's iCalendar vdir.
- vdirsyncer transports vdir resources through CalDAV.
- Radicale owns its private server storage and serves CalDAV clients.
- Calendar or task clients communicate with Radicale, not with ClearHead files.

The normative identity, field mapping, recurrence, migration, and reconciliation rules are defined by the [iCalendar Plan projection specification](https://github.com/ClearHeadToDo-Devs/specifications/blob/main/ics_schedule_spec.md). This document only describes one operational composition.

## Topology

```text
calendar/task clients
        ↕ CalDAV
      Radicale
        ↕ CalDAV
     vdirsyncer
        ↕ filesystem
 workspace plans vdir
        ↕
clearhead sync calendar
        ↕
     .actions files
```

Sharing a host does not collapse these boundaries. Even when Radicale, vdirsyncer, and ClearHead run on one homelab server, ClearHead must not edit Radicale's internal storage. Doing so bypasses CalDAV preconditions, ETags, locking, and server metadata.

## Prerequisites

Install and configure:

- `clearhead` with a user workspace;
- `vdirsyncer`;
- a reachable Radicale account;
- an ordinary VEVENT calendar client, or a VTODO-capable task client.

Choose the integration profile in configuration. `vevent` is the default and synchronizes schedules through ordinary calendars. `vtodo` additionally synchronizes supported task fields such as state, title, priority, and categories:

```json
{
  "plan_component": "vevent"
}
```

Use a client that explicitly supports VTODO only when selecting the `vtodo` profile.

Back up the ClearHead plans vdir and the dedicated Radicale collections before changing an existing deployment.

## Rehearse on localhost first

Use a platform checkout with its pinned submodules initialized. The executable scenarios live in
[`scripts/calendar-e2e/`](https://github.com/ClearHeadToDo-Devs/platform/tree/main/scripts/calendar-e2e),
not in a second cookbook. They need Rust/Cargo to build the binary under test, `curl`, Python 3.9 or newer,
and Radicale, vdirsyncer and Python `icalendar`. The scenario-only Python requirements are declared in
[`requirements.txt`](https://github.com/ClearHeadToDo-Devs/platform/blob/main/scripts/calendar-e2e/requirements.txt);
`icalendar` parses and writes phone edits without inventing another iCalendar format handler. These are
not ClearHead runtime dependencies.

From the **platform checkout root**, with [uv](https://docs.astral.sh/uv/) installed, run this exact host command:

```sh
cargo build --locked --manifest-path clearhead-core/Cargo.toml --bin clearhead --target-dir /tmp/clearhead-calendar-e2e-target &&
uv run --no-project --with-requirements scripts/calendar-e2e/requirements.txt python scripts/calendar-e2e/run.py --clearhead /tmp/clearhead-calendar-e2e-target/debug/clearhead
```

The explicit target directory makes the binary path independent of a host's Cargo cache configuration.
`uv` provisions the Python tools; that dependency-installation step may download packages. The scenarios
themselves communicate only with a throwaway Radicale bound to `127.0.0.1` on an automatically selected port.
They accept no real account, remote endpoint or existing workspace. Nothing contacts Google or a real calendar.
If using an existing virtualenv instead, install the same requirements there and invoke `python` with the same
runner and `--clearhead` arguments. Do not substitute an old installed ClearHead for the freshly built binary.

For each named scenario the runner:

1. makes a private temporary directory, separate HOME/XDG directories, and an explicit VEVENT ClearHead config;
2. removes inherited `CLEARHEAD_*` overrides and runs outside the checkout, so a project `.clearhead` cannot
   shadow the disposable user workspace (including when `--config` is supplied);
3. renders the shared config templates, starts Radicale, creates the test principal/calendar over CalDAV,
   and initializes a fresh user workspace and `rehearsal` charter;
4. discovers the existing matching collections with vdirsyncer;
5. runs each cycle as **vdirsyncer sync → clearhead sync calendar → vdirsyncer sync**, stopping at a failed step;
6. uses `curl` GET/PUT with ETags and `If-Match` for phone-style edits, never Radicale's private files;
7. stops and waits for Radicale, even if a check fails, while retaining configs, workspace, command output,
   exit codes and server logs under the printed artifact directory.

The only account is `e2e` with the deliberately public password `throwaway-local-only`. Plaintext htpasswd
and HTTP are acceptable **only** in this disposable loopback example. They are not production security advice.
Each run uses fresh storage and vdirsyncer status; it never resets your existing pair.

| Named check | Contract |
| --- | --- |
| `01_one_off_stays_one_action_after_three_cycles` | One scheduled Action, one non-recurring event, still the original single Action after three cycles; regression for `=one-off-dup`. |
| `02_habit_becomes_one_recurring_series` | Decision 64 `add habit --rrule` creates one native Habit and one recurring event series. |
| `03a_caldav_move_lands_on_action` | A CalDAV move updates the original Action schedule, retains its title and remains stable on another cycle (expected PASS). |
| `03b_caldav_retitle_lands_on_action` | A CalDAV retitle updates the original Action title, retains its schedule and remains stable on another cycle (Decision 64 XFAIL). |
| `04_caldav_series_edit_lands_on_habit` | A phone-created series becomes a Habit; a later series retitle and move update that Habit without duplicating the remote series. |
| `05_same_field_conflict_is_held_with_exit_2` | Divergent schedule edits retain both values, stop at ClearHead with exit 2, and remain unresolved on dry-run. |
| `06_empty_or_moved_vdir_deletes_nothing` | Probe moved and empty plans vdirs through the service chain. Direct ClearHead sync against an emptied vdir must refuse with nonzero exit and byte-identical local data. An explicit `--force-delete` probe must unschedule the original Action. Every probe preserves remote hrefs, ETags and content. |

The Habit checks and one-off retitle check **run**, not skip. Only assertions whose messages start with
`Decision 64:` can be `XFAIL`; any other assertion in those checks is `FAIL`.
Core currently pins VEVENT title reconciliation as `NoOp` in `workspace/calendar/reconcile.rs:2894`
(`one_off_vevent_reconciles_schedule_only`); the 2026-12-03 host run exposed this in the former combined 03.
Move and retitle now run independently so this known title gap cannot hide a schedule regression.
An unexpected pass (`XPASS`) is red: remove the marker in a test commit once the contract lands. A setup,
transport or process error is `ERROR`, never an expected failure. Ordinary regressions are `FAIL`; in particular,
the known one-off duplication is not hidden by an expected-failure marker. Exit 0 means only PASS/XFAIL,
exit 1 means FAIL/XPASS/ERROR, and exit 2 means missing prerequisites (no scenarios ran).

List the checks, or run only one after provisioning the tools:

```sh
python scripts/calendar-e2e/run.py --list
uv run --no-project --with-requirements scripts/calendar-e2e/requirements.txt python scripts/calendar-e2e/run.py --clearhead /tmp/clearhead-calendar-e2e-target/debug/clearhead --scenario 05_same_field_conflict_is_held_with_exit_2
```

`--scenario` is repeatable. Artifacts default to a fresh, mode-0700 `clearhead-calendar-e2e-*` parent in the
system temporary directory; `--artifacts /some/private/scratch` supplies your own private parent instead.
It must not be inside any project `.clearhead` workspace.
Inspect `commands.log` and `radicale.log` in each printed scenario directory. Scenario 06 also writes
`safety-probes.jsonl`: each probe's state, stopping step (`pull`, `clearhead` or `push`), exit code and complete
before/after resource maps (href, ETag and byte-exact content encoded as hex), plus local workspace snapshots, including on assertion failure.
After inspection, remove only those
throwaway directories; do not point cleanup at a live workspace or Radicale store. Runner safety checks need no services:

```sh
PYTHONDONTWRITEBYTECODE=1 python3 -m unittest discover -s scripts/calendar-e2e -v
```

The live scenarios are an explicit host/deployment check, not silently part of Core's Rust gate. A sandbox
without Radicale and vdirsyncer cannot validate the chain; a missing-prerequisite result is not a passing rehearsal.

## Choose the filesystem boundary

The default user-workspace vdir is:

```text
~/.local/share/clearhead/plans/
```

Its immediate child directories are charter-scoped collections, each named by the id its charter's document
declares, with the charter's alias in its `displayname` file:

```text
plans/
├── 01951111-0000-7000-8000-000000000002/
│   ├── displayname        (financial)
│   └── <resource>.ics
└── 01951111-0000-7000-8000-000000000003/
    ├── displayname        (reflections)
    └── <resource>.ics
```

A charter whose document declares no `id` has no collection; `clearhead doctor` reports it, and `clearhead sync
calendar` warns that its scheduled Actions are not synced. A new resource in a known collection is expected; an unknown immediate child directory is quarantined rather than silently creating a charter. Inspect it with `clearhead doctor`. `clearhead doctor --fix --dry-run` previews removal, and `clearhead doctor --fix` removes it locally with a warning because vdirsyncer may propagate that deletion to the CalDAV server.

The location is not configurable; point vdirsyncer at it rather than moving it. Confirm the resolved path before connecting a transport:

```sh
clearhead debug
```

## Configure vdirsyncer

The rehearsal's configuration **is this guide's example**, not a separately maintained INI block:

- [`vdirsyncer.conf.in`](https://github.com/ClearHeadToDo-Devs/platform/blob/main/scripts/calendar-e2e/vdirsyncer.conf.in)
  defines pair `clearhead`, the `.ics` filesystem storage, CalDAV storage, an explicit collection (the `rehearsal` charter's id) with `metadata = ["displayname"]`,
  and a separate vdirsyncer status directory.
- [`radicale.conf.in`](https://github.com/ClearHeadToDo-Devs/platform/blob/main/scripts/calendar-e2e/radicale.conf.in)
  defines the loopback listener, test-user authentication, owner-only rights and private server storage.

The runner substitutes `$ROOT` with the fresh scenario directory and `$PORT` with its selected loopback port.
The resulting `vdirsyncer.conf`, `radicale.conf`, `clearhead.json` and mode-0600 `users` file are retained together
in that directory, so you can inspect the exact configuration that produced a result. For a manual replay while
a test server is running, pass the rendered configuration explicitly: `vdirsyncer --config /path/to/vdirsyncer.conf sync clearhead`.
The runner stops its server before returning; a later replay requires starting Radicale with that rendered config.

For a real service, adapt these templates rather than copying the throwaway credentials unchanged:

1. Set the filesystem `path` to the resolved live workspace's `plans/`, and `status_path` to a persistent,
   private directory belonging to the service account. Keep it out of the plans vdir and back it up with the pair.
2. Set `collections = ["from a"]`, so the pair syncs exactly the collections ClearHead created under
   `plans/` and never pulls a calendar made only on the server down as a charter (platform Decision 75);
   events added to a ClearHead calendar from a phone still sync. An explicit list of charter ids (`ls plans/`)
   also works, for example to begin with one collection. Set `metadata = ["displayname"]` on the pair so
   `vdirsyncer metasync clearhead` gives each remote calendar its charter's name; without it the server names
   each calendar by its id.
3. Replace the CalDAV URL with your actual account's HTTPS URL and use real credentials. Replace the test
   `password` line with a secret-manager lookup, for example `password.fetch = ["command", "pass", "radicale/USERNAME"]`.
   Initialize that entry with `pass insert radicale/USERNAME` before discovery. Do not keep both password settings.
4. Configure production Radicale authentication and TLS (directly or through your trusted reverse proxy),
   and protect its private storage. Never expose the test plaintext htpasswd listener on a public interface.
5. Install the adapted vdirsyncer config for the service account, then discover and inspect the mapping before
   enabling any sync job. The localhost template by itself deliberately cannot connect to your real account.

Consult the vdirsyncer and Radicale documentation for deployment-specific settings. Do not add an automatic
conflict winner or automate `--force-delete` to make an empty collection synchronize.

Use a dedicated Radicale account or collection namespace for ClearHead during the initial deployment. Do not reset an account that also contains unrelated calendars.

Discover collections and inspect the proposed mapping:

```sh
vdirsyncer discover clearhead
```

The local charter directories and remote CalDAV collections should correspond. Resolve naming surprises before the first synchronization. Discovery records the current collection set; when ClearHead later creates a Plan resource in a new charter directory, run discovery again and explicitly approve the matching remote collection. Collection creation is an operator step, never part of the timer (Decision 75).

A calendar that discovery creates carries the server's default name (Radicale reports its path, `user/<id>`), so
the first `vdirsyncer metasync` stops on a `displayname` conflict. Set that calendar's name once on the server
to the charter's alias (any CalDAV client, or a `PROPPATCH` of `DAV:displayname`); then metasync agrees and keeps
it current.

## Seed a fresh remote

For a genuinely new, dedicated remote collection set, the local Plan vdir can be the initial source:

```sh
vdirsyncer sync clearhead
```

Do not assume that "remote wins" or "local wins" is safe when both sides already contain data. Back up both sides, choose the intended source explicitly, and reset only the dedicated ClearHead collections before seeding.

After seeding, check that ClearHead still reads every series and one-off. A dry-run sync parses each resource and should propose no changes:

```sh
clearhead sync calendar --dry-run
```

## Prove the loop manually

Do not automate the composition until both directions work manually.

### Calendar to ClearHead

1. Create an event in the VEVENT profile, or a task in the VTODO profile.
2. Give it a distinctive schedule. For VTODO, also set a title, priority, and category.
3. Synchronize the transport:

   ```sh
   vdirsyncer sync clearhead
   ```

4. Preview ClearHead reconciliation:

   ```sh
   clearhead sync calendar --dry-run
   ```

5. Apply it:

   ```sh
   clearhead sync calendar
   ```

6. Confirm that a new scheduled root Action appears in the charter selected by the resource's collection directory. Legacy VEVENT reconciliation seeds display text at adoption but subsequently reconciles schedule only; VTODO continues to reconcile supported task fields. Decision 64 requires VEVENT title edits to return too: the retitle scenario tests that destination, rather than treating legacy schedule-only behavior as success.

### ClearHead to calendar

1. Add or reschedule an Action. In the VTODO profile, also edit a priority or context.
2. Project it into the vdir:

   ```sh
   clearhead sync calendar
   ```

3. Push the vdir change:

   ```sh
   vdirsyncer sync clearhead
   ```

4. Confirm that the client shows the updated VEVENT or VTODO.

### Acceptance checklist

Before enabling a timer, verify:

- calendar-created VEVENT/VTODO → a new native Action without reusing the foreign UID as Action identity;
- schedule moves in either direction, including a recurring `RECURRENCE-ID` move, retain the same Action and original occurrence key;
- VEVENT leaves Action state and task metadata local;
- VTODO title, description, `PRIORITY` 1–9, `CATEGORIES`, and supported state changes reconcile in both directions;
- deleting an established Plan unschedules the Action without cancelling or deleting it;
- an arbitrary client-generated UID and transport-selected filename are retained after synchronization;
- changing `plan_component` is shown by `--dry-run`, converts each master with all same-UID overrides, and is idempotent on the next sync;
- alarms and unrecognized calendar properties survive ClearHead-owned field updates.

## Routine synchronization order

A complete cycle is:

```sh
vdirsyncer sync clearhead
clearhead sync calendar
vdirsyncer sync clearhead
```

The first transport pass pulls client edits. ClearHead then reconciles the local vdir with Actions. The second transport pass pushes ClearHead changes. In a shell, use `&&` between these commands (or a script with fail-fast handling); pasting three unconditional commands can push after an unresolved conflict. ClearHead exit 2 means a conflict remains, not a successful sync with a warning.

Do not run multiple copies of this cycle concurrently. ClearHead uses a workspace writer lock, while vdirsyncer maintains its own synchronization state; neither tool can make the combined three-command transaction atomic.

## systemd user timer

After the manual acceptance test passes, a user service can preserve the required ordering.

`~/.config/systemd/user/clearhead-calendar-sync.service`:

```ini
[Unit]
Description=Synchronize ClearHead Plans through CalDAV
After=network-online.target
Wants=network-online.target

[Service]
Type=oneshot
WorkingDirectory=%h
ExecStart=/usr/bin/vdirsyncer sync clearhead
ExecStart=/usr/local/bin/clearhead sync calendar
ExecStart=/usr/bin/vdirsyncer sync clearhead
```

Adjust executable paths using `command -v clearhead` and `command -v vdirsyncer`.

`~/.config/systemd/user/clearhead-calendar-sync.timer`:

```ini
[Unit]
Description=Periodically synchronize ClearHead calendar Plans

[Timer]
OnBootSec=2m
OnUnitActiveSec=5m
Persistent=true

[Install]
WantedBy=timers.target
```

Enable it:

```sh
systemctl --user daemon-reload
systemctl --user enable --now clearhead-calendar-sync.timer
systemctl --user list-timers clearhead-calendar-sync.timer
```

Inspect failures rather than blindly retrying them:

```sh
systemctl --user status clearhead-calendar-sync.service
journalctl --user -u clearhead-calendar-sync.service
```

Multiple `ExecStart` lines are intentional for a `Type=oneshot` service. If a step fails, systemd stops the sequence; this prevents a later transport pass from hiding an unresolved ClearHead or vdirsyncer conflict.

## Conflicts and failure boundaries

Two independent conflict layers exist:

1. **vdirsyncer conflicts** concern two versions of an iCalendar resource.
2. **ClearHead conflicts** concern independently edited Action and Plan fields relative to their last agreed merge base.

`clearhead doctor`, run on the machine that syncs, lists each ClearHead conflict and deferred kind change with both values and the commands that decide it. To pass them on from a scheduler, filter the JSON report, since other warnings also exit 1:

```sh
clearhead doctor --json | jq -r '.findings[] | select(.code | startswith("calendar-")) | .message'
```

Each of these findings also carries a `decision`: the fields that differ, with both values, and each choice with the argv that makes it (Core's `docs/calendar-sync.md`). A script or client can offer those choices; it should not pick one for you.

Resolve the layer reporting the conflict. Do not delete synchronization state or choose a blanket winner merely to make the next timer run green.

Useful diagnostics:

```sh
vdirsyncer sync clearhead
clearhead sync calendar --dry-run
clearhead debug
clearhead doctor
```

Deleting an established Plan resource unschedules its Action; it does not cancel or delete the Action. Use `clearhead cancel action` for a local lifecycle change, or VTODO `STATUS:CANCELLED` when using the task-client profile.

## Missing or empty vdir: stop, do not force deletion

With existing sync history, `clearhead sync calendar` exits **1** without changing Actions, sync state or
calendar resources when the whole `plans/` vdir is missing or every collection with sync history is empty
(Decision 69). It names `--force-delete` in the refusal. Dry-run applies the same guard. A first sync with no
history still publishes normally. Deleting one collection's last event while another historied collection
holds events is an ordinary deletion: the corresponding Action is unscheduled, not cancelled or deleted.

For unexpected loss, stop the timer and inspect `clearhead debug`, the filesystem boundary, transport logs
and collection mapping. Keep vdirsyncer's status database: deleting it destroys its baseline. Restore the
correct local directory/mount, preview reconciliation, and confirm remote resources before restarting the
timer. Do not automate a force flag or reset the pair merely to make the next run green.

Only after confirming that the deletions were intentional, preview with
`clearhead sync calendar --force-delete --dry-run`, then apply with
`clearhead sync calendar --force-delete`. This ClearHead flag bypasses its whole-calendar refusal; it does
not change vdirsyncer's separate empty-storage protection. Scenario 06 checks the service chain's moved
and empty probes, direct ClearHead refusal with byte-identical local data, and explicit forced unscheduling.
The direct probes do not push to the server.

## Renaming a charter

A collection is named by its charter's id, so `clearhead rename charter` and `update charter --alias` never move
it. They rewrite its `displayname`, and the next `vdirsyncer metasync clearhead` renames the remote calendar in
place (measured with Radicale 3 and vdirsyncer 0.21, platform Decision 74). Nothing is created or emptied, so
no step here needs `--force-delete`.

## Reset and reseed

When the dedicated test deployment is disposable:

1. stop the timer;
2. back up the local plans vdir and remote collections;
3. decide whether local ClearHead data or the remote collection is canonical;
4. clear only the dedicated destination collections and the corresponding vdirsyncer status for this pair, following vdirsyncer's documentation;
5. run discovery again;
6. perform one transport sync;
7. run `clearhead sync calendar --dry-run` and inspect every proposed change;
8. apply the reconciliation and complete the acceptance checklist;
9. re-enable the timer.

Never reset Radicale's entire storage directory as part of this procedure. Radicale's private files are not the ClearHead integration surface.

## Replaceable components

This recipe chooses Radicale, vdirsyncer, and systemd, but none are required by the ClearHead data contract. Another CalDAV server, filesystem synchronization tool, scheduler, or manual process can replace them as long as ClearHead sees a standards-compliant VEVENT/VTODO vdir at the workspace's `plans/` directory.
