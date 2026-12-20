# Put your actions and Habits on a calendar

In this tutorial you schedule an action and a Habit, sync them to calendar
files, change one on the calendar side, settle a conflict, and then carry the
calendar to a CalDAV server, which is what a phone subscribes to. You need a
ClearHead build with `sync calendar` (0.15.0 or later), GNU `date`, and, for
the last part, [vdirsyncer](https://vdirsyncer.pimutils.org/) and
[Radicale](https://radicale.org/) (or `uv`, which runs both without
installing them).

## Set up a demo workspace

Work in a throwaway workspace so nothing touches your own. A config file names
its data directory, and a small function passes that config to every command.
Run everything from the demo directory: inside a project, ClearHead uses the
project's workspace instead.

```sh
DEMO=$(mktemp -d)
cd "$DEMO"
printf '{"data_dir": "%s"}\n' "$DEMO/data" > "$DEMO/config.json"
ch() { clearhead --config "$DEMO/config.json" "$@"; }
ch init --user --name demo
ch update charter demo --state active
```

## Schedule an action

An action with an `@` time is a one-off calendar event.

```sh
ch add action 'Call the dentist' --alias dentist \
    --scheduled-at "$(date -d tomorrow +%F)T09:00/$(date -d tomorrow +%F)T09:30"
ch sync calendar
ls "$DEMO"/data/plans/*/
```

Sync reports one push. Each charter gets one calendar, a folder under `plans/`
named by the charter's id, holding one `.ics` file per event and a
`displayname` file with the charter's alias. Times without a zone are written
in this machine's time zone.

## Change it on the calendar

A phone's edit arrives as a changed file in `plans/`. Without a phone, change
the file yourself: move the appointment to 14:00.

```sh
EVENT=$(grep -l 'SUMMARY:Call the dentist' "$DEMO"/data/plans/*/*.ics)
sed -i 's/T090000/T140000/; s/T093000/T143000/' "$EVENT"
ch sync calendar
ch show action dentist
```

Sync reports one pull, and the action's `@` now reads 14:00. Each field
merges on its own against the value both sides last agreed on: a change on one
side is taken, and the same change on both sides is kept.

## Add a Habit

A Habit is a recurring action. It lives in a `.habits.actions` file beside the
charter's actions, with an `R:` rule; `normalize` gives it an id.

```sh
START=$(date -d '-3 days' +%F)
echo "[ ] Water the plants @${START}T08:00/${START}T08:15 R:FREQ=DAILY" \
    > "$DEMO/data/charters/next.habits.actions"
ch normalize file -w "$DEMO/data/charters/next.habits.actions"
ch apply habits
ch sync calendar
ch read actions
```

`apply habits` creates an action for each occurrence that has arrived (here
the last three days, and today's once 08:00 has passed), and `sync calendar` writes the Habit as one
recurring event. They stay two commands: sync never creates occurrences, so
run `apply habits` first. A move of one occurrence on the phone waits until
`apply habits` creates that occurrence, then lands on it.

## Settle a conflict

When both sides change the same field differently, sync keeps both as they
are, reports a conflict and exits 2. Rename the appointment on both sides:

```sh
ch update action dentist --name 'Call Dr. Lee'
sed -i 's/^SUMMARY:Call the dentist/& about the crown/' "$EVENT"
ch sync calendar < /dev/null; echo "exit $?"
ch doctor
```

`doctor` names both values and the command for each choice. In a terminal,
`sync calendar` asks instead: keep here, take the calendar's, or decide later.
Off a terminal (a timer, a script) it never asks. Take the calendar's name:

```sh
ch sync calendar --conflict calendar --action dentist
ch sync calendar
```

The second run reports **Already in sync**.

## Carry the calendar to a server

ClearHead never talks to a server; vdirsyncer copies `plans/` to and from one.
Start a throwaway Radicale with no passwords, listening only on this machine:

```sh
uvx radicale --server-hosts 127.0.0.1:5232 --auth-type none \
    --storage-filesystem-folder "$DEMO/radicale" --logging-level warning &
```

Then pair `plans/` with it. The `plans` pair carries the events and picks no
winner when both sides change one between runs. The `plans_names` pair only
carries each calendar's name, and ClearHead's name (the charter's alias)
wins, so a new calendar never needs naming by hand. `collections = ["from a"]`
syncs only ClearHead's own calendars: one made on the server never becomes a
charter.

```sh
mkdir -p "$DEMO/vdirsyncer"
cat > "$DEMO/vdirsyncer/config" <<EOF
[general]
status_path = "$DEMO/vdirsyncer/status/"

[pair plans]
a = "plans_local"
b = "plans_server"
collections = ["from a"]

[pair plans_names]
a = "plans_local"
b = "plans_server"
collections = ["from a"]
metadata = ["displayname"]
conflict_resolution = "a wins"

[storage plans_local]
type = "filesystem"
path = "$DEMO/data/plans/"
fileext = ".ics"

[storage plans_server]
type = "caldav"
url = "http://127.0.0.1:5232/demo/"
username = "demo"
password = "unused"
EOF
vds() { uvx vdirsyncer --config "$DEMO/vdirsyncer/config" "$@"; }
yes | vds discover plans
vds discover plans_names
vds sync plans
vds metasync plans_names
```

`discover` asks before creating each calendar on the server, so a new charter
reaches the server only after someone runs it. A phone (DAVx5, iOS) or a
desktop client subscribed to `http://127.0.0.1:5232/demo/` now shows a
calendar named **demo** with the appointment and the daily Habit.

One full round trip, in this order, takes in the server's changes and sends
yours back:

```sh
vds sync plans
ch apply habits
ch sync calendar
vds sync plans
vds metasync plans_names
```

Stop the demo server with `kill %1` and remove `$DEMO` when you're done.

How sync decides is in [How calendar sync works](../calendar-sync.md).
