//! An Action without `@` removes its calendar event only when the merge says
//! the Action cleared a schedule both sides had agreed on. When the calendar
//! holds a block the Action never agreed to, the two differ, and process.md
//! (Plans) has differing values "presented for resolution, never silently
//! decided" (=conflict-not-deletion).

use std::path::PathBuf;

use clearhead_cli::filesystem::calendar::{CalendarSyncResult, sync_calendar_with_component};
use clearhead_core::workspace::parse_actions;
use clearhead_core::{PlanComponentKind, SyncConflictChoice, SyncConflictResolution};

const CHARTER: &str = "01951111-0000-7000-8000-0000000000f2";
const SCHEDULE: &str = " @2037-01-05T09:00:00Z/2037-01-05T10:00:00Z";
const BOTH_CODECS: [PlanComponentKind; 2] = [PlanComponentKind::VEvent, PlanComponentKind::VTodo];

struct Published {
    _temp: tempfile::TempDir,
    project: PathBuf,
    actions: PathBuf,
    resource: PathBuf,
    codec: PlanComponentKind,
}

impl Published {
    /// One Action at 2037-01-05 09:00-10:00 UTC, published and agreed on.
    fn new(codec: PlanComponentKind) -> Self {
        let temp = tempfile::tempdir().unwrap();
        let project = temp.path().join("project");
        let charters = project.join(".clearhead/charters");
        std::fs::create_dir_all(&charters).unwrap();
        std::fs::write(
            charters.join("home.md"),
            format!("---\nid: {CHARTER}\n---\n# Home\n"),
        )
        .unwrap();
        let actions = charters.join("home.actions");
        std::fs::write(
            &actions,
            format!("[ ] buy soap{SCHEDULE} #01951111-0000-7000-8000-0000000000a2\n"),
        )
        .unwrap();
        let mut ws = Published {
            _temp: temp,
            resource: PathBuf::new(),
            project,
            actions,
            codec,
        };
        ws.sync();
        ws.resource = std::fs::read_dir(ws.project.join(".clearhead/plans").join(CHARTER))
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "ics"))
            .expect("the first sync publishes the Action");
        assert_eq!(ws.sync().applied, Default::default(), "both sides agree");
        ws
    }

    fn sync(&self) -> CalendarSyncResult {
        sync_calendar_with_component(&self.project, None, self.codec).unwrap()
    }

    fn resolve(&self, prefer: SyncConflictResolution) -> CalendarSyncResult {
        let choice = SyncConflictChoice {
            prefer,
            action: None,
        };
        sync_calendar_with_component(&self.project, Some(&choice), self.codec).unwrap()
    }

    fn clear_schedule(&self) {
        self.edit_action(SCHEDULE, "");
    }

    fn edit_action(&self, old: &str, new: &str) {
        let text = std::fs::read_to_string(&self.actions).unwrap();
        assert!(text.contains(old), "{text}");
        std::fs::write(&self.actions, text.replace(old, new)).unwrap();
    }

    /// Forget the link and every merge base: nothing records an agreement.
    fn forget_history(&self) {
        let data = self.project.join(".clearhead");
        std::fs::remove_file(data.join("charters/.home.json")).unwrap();
        std::fs::remove_file(data.join("sync/plans.json")).unwrap();
    }

    /// Rewrite the event's bounds as a calendar app would: a VEVENT ends at a
    /// DTEND, a VTODO after a DURATION.
    fn calendar_moves_to(&self, start: &str, minutes: i64) {
        let ends = chrono::NaiveDateTime::parse_from_str(start, "%Y%m%dT%H%M%SZ").unwrap()
            + chrono::Duration::minutes(minutes);
        let source = std::fs::read_to_string(&self.resource).unwrap();
        let rewritten = source
            .split_inclusive("\r\n")
            .map(|line| {
                if line.starts_with("DTSTART") {
                    format!("DTSTART:{start}\r\n")
                } else if line.starts_with("DTEND") {
                    format!("DTEND:{}\r\n", ends.format("%Y%m%dT%H%M%SZ"))
                } else if line.starts_with("DURATION") {
                    format!("DURATION:PT{minutes}M\r\n")
                } else {
                    line.to_string()
                }
            })
            .collect::<String>();
        assert_ne!(rewritten, source);
        std::fs::write(&self.resource, rewritten).unwrap();
    }

    fn event(&self) -> Option<String> {
        std::fs::read_to_string(&self.resource).ok()
    }

    /// The Action's block as UTC text, or None without `@`.
    fn block(&self) -> Option<(String, Option<String>)> {
        use clearhead_core::domain::time::{planned_end, planned_start};
        let parsed = parse_actions(&std::fs::read_to_string(&self.actions).unwrap()).unwrap();
        let utc = |time: chrono::DateTime<chrono::Local>| {
            time.to_utc().format("%Y%m%dT%H%M%SZ").to_string()
        };
        let planned = parsed[0].planned.as_ref();
        planned_start(planned).map(|start| (utc(start), planned_end(planned).map(utc)))
    }

    /// Two syncs in a row leave the event alone and ask both times.
    fn assert_keeps_asking(&self) {
        let before = self.event().expect("the event exists");
        for run in ["first", "second"] {
            let result = self.sync();
            assert_eq!(
                result.applied.conflict, 1,
                "{} {run} sync: {:?}",
                self.codec, result.report
            );
            assert!(result.report.lifecycle.is_empty(), "{:?}", result.report);
            assert_eq!(
                self.event().as_deref(),
                Some(before.as_str()),
                "{} {run} sync",
                self.codec
            );
            assert_eq!(self.block(), None, "{} {run} sync", self.codec);
        }
    }
}

#[test]
fn a_schedule_the_two_sides_never_agreed_on_stays_a_conflict() {
    for codec in BOTH_CODECS {
        let ws = Published::new(codec);
        ws.clear_schedule();
        ws.forget_history();

        ws.assert_keeps_asking();
    }
}

#[test]
fn clearing_a_schedule_the_calendar_moved_is_a_conflict() {
    for codec in BOTH_CODECS {
        let ws = Published::new(codec);
        ws.clear_schedule();
        ws.calendar_moves_to("20370106T110000Z", 60);

        ws.assert_keeps_asking();
    }
}

/// Clearing `@` removes the whole block, so a change to either bound counts.
#[test]
fn clearing_a_schedule_the_calendar_lengthened_is_a_conflict() {
    for codec in BOTH_CODECS {
        let ws = Published::new(codec);
        ws.clear_schedule();
        ws.calendar_moves_to("20370105T090000Z", 150);

        ws.assert_keeps_asking();
    }
}

#[test]
fn a_schedule_conflict_does_not_hold_back_a_rename() {
    for codec in BOTH_CODECS {
        let ws = Published::new(codec);
        ws.clear_schedule();
        ws.edit_action("buy soap", "buy hand soap");
        ws.calendar_moves_to("20370106T110000Z", 60);

        assert_eq!(ws.sync().applied.conflict, 1);

        let event = ws.event().expect("the event survives");
        assert!(event.contains("SUMMARY:buy hand soap"), "{event}");
        assert!(event.contains("DTSTART:20370106T110000Z"), "{event}");
        ws.assert_keeps_asking();
    }
}

#[test]
fn preferring_the_calendar_takes_its_whole_block() {
    for codec in BOTH_CODECS {
        let ws = Published::new(codec);
        ws.clear_schedule();
        ws.calendar_moves_to("20370105T090000Z", 150);
        assert_eq!(ws.sync().applied.conflict, 1);

        ws.resolve(SyncConflictResolution::PreferCalendar);

        assert_eq!(
            ws.block(),
            Some(("20370105T090000Z".into(), Some("20370105T113000Z".into()))),
            "{codec}"
        );
        assert!(ws.event().is_some(), "{codec}");
        // The calendar's UTC time goes back once in the host's zone (Decision 77).
        ws.sync();
        assert_eq!(
            ws.block(),
            Some(("20370105T090000Z".into(), Some("20370105T113000Z".into()))),
            "{codec}"
        );
        assert_eq!(ws.sync().applied, Default::default(), "{codec}");
    }
}

#[test]
fn preferring_the_action_removes_the_event() {
    for codec in BOTH_CODECS {
        for forgotten in [false, true] {
            let ws = Published::new(codec);
            ws.clear_schedule();
            if forgotten {
                ws.forget_history();
            } else {
                ws.calendar_moves_to("20370106T110000Z", 60);
                assert_eq!(ws.sync().applied.conflict, 1);
            }

            ws.resolve(SyncConflictResolution::PreferAction);

            assert_eq!(ws.event(), None, "{codec} forgotten={forgotten}");
            assert_eq!(ws.block(), None);
            assert_eq!(ws.sync().applied, Default::default(), "{codec}");
        }
    }
}

#[test]
fn clearing_an_agreed_schedule_still_removes_the_event() {
    for codec in BOTH_CODECS {
        let ws = Published::new(codec);
        ws.clear_schedule();

        let result = ws.sync();

        assert_eq!(result.applied.conflict, 0);
        assert_eq!(ws.event(), None, "{codec}");
    }
}
