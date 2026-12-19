mod common;

use common::{ROOT_ID, TestEnv, snapshot_tree};
use predicates::str::contains;

use clearhead_cli::filesystem::{
    calendar::{read_calendar_resources, read_plans_sync_store, sync_calendar_with_component},
    init_workspace, insert_action, load_domain_model,
};
use clearhead_core::config::PlanComponentKind;
use clearhead_core::workspace::InitRequest;
use clearhead_core::workspace::calendar::ics::plan_id_from_ics_uid;
use clearhead_core::workspace::sidecar::parse_sidecar;
use clearhead_core::{Action, ActionState};
use uuid::Uuid;

#[test]
fn user_workspace_one_off_stays_one_action_after_three_calendar_syncs() {
    for component in [PlanComponentKind::VEvent, PlanComponentKind::VTodo] {
        for block in ["2027-01-05T09:00Z", "2027-01-05T09:00Z/2027-01-05T10:00Z"] {
            let temp = tempfile::tempdir().unwrap();
            // User scope has no .clearhead wrapper, just as `init --user` does.
            let root = temp.path().join("user-data");
            init_workspace(
                &root,
                &InitRequest {
                    name: "Rehearsal".into(),
                    workspace_id: Uuid::now_v7(),
                    root_id: Uuid::now_v7(),
                    root_objective_id: Uuid::now_v7(),
                    created_at: "2026-12-05".into(),
                },
            )
            .unwrap();
            let actions_path = root.join("charters/next.actions");
            let action = Action {
                name: "One-off rehearsal".into(),
                planned: Some(block.parse().unwrap()),
                ..Default::default()
            };
            let id = insert_action(&root, &actions_path, action, None)
                .unwrap()
                .action_id;
            let expected_plan_id = plan_id_from_ics_uid(&id.to_string());
            let mut stable = None;

            for cycle in 1..=3 {
                sync_calendar_with_component(&root, None, component).unwrap();
                let model = load_domain_model(&root).unwrap();
                let actions = model.all_actions();
                assert_eq!(actions.len(), 1, "{component:?}, {block}, cycle {cycle}");
                let action = actions[0];
                assert_eq!(
                    action.id, id,
                    "no uuid-v5 realization may replace the Action"
                );
                assert_eq!(action.state, ActionState::NotStarted);
                assert_eq!(action.planned, Some(block.parse().unwrap()));
                assert_eq!(action.plan_id, Some(expected_plan_id));
                assert!(action.external_occurrence_key.is_none());

                let resources = read_calendar_resources(&root).unwrap();
                assert_eq!(resources.len(), 1, "plans vdir must hold one resource");
                let source = String::from_utf8(resources[0].bytes.clone()).unwrap();
                assert!(source.contains(&format!("UID:{id}")));
                assert!(!source.contains("RRULE"));
                let sidecar = std::fs::read_to_string(root.join("charters/.next.json")).unwrap();
                let metadata = parse_sidecar(&sidecar).unwrap();
                let link = metadata.actions[&id.to_string()].plan.as_ref().unwrap();
                assert_eq!(link.uid, id.to_string());
                assert!(link.occurrence_key.is_none());
                let store = read_plans_sync_store(&root, &root.join("plans")).unwrap();
                assert_eq!(store.actions.len(), 1);
                assert!(store.actions.contains_key(&id));

                let snapshot = (
                    std::fs::read_to_string(&actions_path).unwrap(),
                    sidecar,
                    source,
                    std::fs::read_to_string(root.join("sync/plans.json")).unwrap(),
                );
                if let Some(previous) = &stable {
                    assert_eq!(&snapshot, previous, "repeat sync must be byte-stable");
                }
                stable = Some(snapshot);
            }
        }
    }
}

// A one-off's block keeps its written time frame (ics_schedule_spec.md),
// except that a time without a zone is in the sync host's zone (Decision 77):
// it is written with the host's TZID and VTIMEZONE, or floating on a host
// whose zone has no IANA name. A date stays a date, and an offset names its
// instant.

/// The zones a host may run in, with the IANA name ClearHead finds for each:
/// UTC, US Pacific, and US Pacific as a POSIX rule, which has no name.
const ZONES: [(&str, Option<&str>); 3] = [
    ("UTC", Some("Etc/UTC")),
    ("America/Los_Angeles", Some("America/Los_Angeles")),
    ("PST8PDT,M3.2.0,M11.1.0", None),
];
const DENTIST: &str = "01951111-0000-7000-8000-0000000000d1";

fn sync(env: &TestEnv, zone: &str) {
    env.command()
        .env("TZ", zone)
        .args(["sync", "calendar"])
        .assert()
        .success();
}

fn assert_idle(env: &TestEnv, zone: &str) {
    let before = snapshot_tree(&env.data_dir);
    env.command()
        .env("TZ", zone)
        .args(["sync", "calendar"])
        .assert()
        .success()
        .stdout(contains("Already in sync."));
    assert_eq!(snapshot_tree(&env.data_dir), before, "TZ={zone}");
}

/// A workspace holding one Dentist one-off planned at `block`, synced once
/// in `zone` with `component`; returns its event's file.
fn pushed(component: &str, zone: &str, block: &str) -> (TestEnv, std::path::PathBuf) {
    let env = TestEnv::new();
    env.declare_root();
    env.write_config(&format!(r#"{{"plan_component":"{component}"}}"#));
    env.write_actions(
        "next.actions",
        &format!("[ ] Dentist @{block} #{DENTIST}\n"),
    );
    sync(&env, zone);
    let path = env.data_dir.join(format!("plans/{ROOT_ID}/{DENTIST}.ics"));
    (env, path)
}

fn actions(env: &TestEnv) -> String {
    std::fs::read_to_string(env.data_dir.join("charters/next.actions")).unwrap()
}

/// A time without a zone as the host writes it: in its named zone, which the
/// resource defines, or floating.
fn assert_unzoned(resource: &str, name: Option<&str>, property: &str, wall: &str) {
    match name {
        Some(name) => {
            assert!(
                resource.contains(&format!("{property};TZID={name}:{wall}\r\n")),
                "{name}: {resource}"
            );
            assert!(
                resource.contains(&format!("BEGIN:VTIMEZONE\r\nTZID:{name}\r\n")),
                "{name}: {resource}"
            );
        }
        None => {
            assert!(
                resource.contains(&format!("{property}:{wall}\r\n")),
                "{resource}"
            );
            assert!(!resource.contains("TZID"), "{resource}");
        }
    }
}

#[test]
fn an_unzoned_one_off_is_pushed_in_the_host_zone() {
    for (zone, name) in ZONES {
        for block in ["2027-01-05T12:00", "2027-01-05T12:00/2027-01-05T13:00"] {
            let (env, path) = pushed("vevent", zone, block);
            let event = std::fs::read_to_string(&path).unwrap();
            assert_unzoned(&event, name, "DTSTART", "20270105T120000");
            if block.contains('/') {
                assert_unzoned(&event, name, "DTEND", "20270105T130000");
            }
            assert_idle(&env, zone);
            assert!(
                actions(&env).contains(&format!("@{block} ")),
                "{}",
                actions(&env)
            );
        }
    }
}

#[test]
fn a_dated_or_offset_one_off_is_pushed_in_its_written_frame_on_any_machine() {
    let cases: [(&str, &[&str]); 3] = [
        ("2027-01-05", &["DTSTART;VALUE=DATE:20270105\r\n"]),
        (
            "2027-01-05/2027-01-06",
            &[
                "DTSTART;VALUE=DATE:20270105\r\n",
                "DTEND;VALUE=DATE:20270107\r\n",
            ],
        ),
        ("2027-01-05T12:00-05:00", &["DTSTART:20270105T170000Z\r\n"]),
    ];
    for (zone, _) in ZONES {
        for (block, lines) in cases {
            let (env, path) = pushed("vevent", zone, block);
            let event = std::fs::read_to_string(&path).unwrap();
            for line in lines {
                assert!(
                    event.contains(line),
                    "TZ={zone} @{block}: {line:?} in {event}"
                );
            }
            assert!(!event.contains("TZID"), "TZ={zone} @{block}: {event}");
            assert_idle(&env, zone);
            assert!(
                actions(&env).contains(&format!("@{block} ")),
                "{}",
                actions(&env)
            );
        }
    }
}

#[test]
fn an_unzoned_one_off_is_pushed_in_the_host_zone_as_a_task() {
    for (zone, name) in ZONES {
        let (env, path) = pushed("vtodo", zone, "2027-01-05T12:00/2027-01-05T13:00");
        let task = std::fs::read_to_string(&path).unwrap();
        assert!(task.contains("BEGIN:VTODO"), "{task}");
        assert_unzoned(&task, name, "DTSTART", "20270105T120000");
        assert_idle(&env, zone);
    }
}

#[test]
fn a_peer_move_of_an_unzoned_one_off_is_pulled_unzoned_on_any_machine() {
    for (zone, _) in ZONES {
        let (env, path) = pushed("vevent", zone, "2027-01-05T12:00/2027-01-05T13:00");
        let event = std::fs::read_to_string(&path).unwrap();
        // The phone moves the block three hours later, in its written zone.
        let moved = event
            .replace("20270105T120000\r\n", "20270105T150000\r\n")
            .replace("20270105T130000\r\n", "20270105T160000\r\n");
        assert_ne!(moved, event, "TZ={zone}: {event}");
        std::fs::write(&path, moved).unwrap();
        sync(&env, zone);
        assert!(
            actions(&env).contains("@2027-01-05T15:00/2027-01-05T16:00 "),
            "TZ={zone}: {}",
            actions(&env)
        );
        assert_idle(&env, zone);
    }
}

#[test]
fn a_peer_move_written_in_another_zone_is_pulled_as_host_wall_time_and_written_back_in_the_host_zone()
 {
    let zone = "America/Los_Angeles";
    let (env, path) = pushed("vevent", zone, "2027-01-05T12:00/2027-01-05T13:00");
    let event = std::fs::read_to_string(&path).unwrap();
    // A travelling phone writes the move in New York time: 18:00 there is
    // 15:00 on the host.
    let moved = event
        .replace(
            "DTSTART;TZID=America/Los_Angeles:20270105T120000",
            "DTSTART;TZID=America/New_York:20270105T180000",
        )
        .replace(
            "DTEND;TZID=America/Los_Angeles:20270105T130000",
            "DTEND;TZID=America/New_York:20270105T190000",
        );
    assert_ne!(moved, event, "{event}");
    std::fs::write(&path, moved).unwrap();
    sync(&env, zone);
    assert!(
        actions(&env).contains("@2027-01-05T15:00/2027-01-05T16:00 "),
        "{}",
        actions(&env)
    );
    sync(&env, zone);
    let event = std::fs::read_to_string(&path).unwrap();
    assert_unzoned(&event, Some(zone), "DTSTART", "20270105T150000");
    assert!(!event.contains("America/New_York"), "{event}");
    assert_idle(&env, zone);
}

#[test]
fn a_floating_event_from_the_calendar_arrives_unzoned_and_goes_back_in_the_host_zone() {
    for (zone, name) in ZONES {
        let env = TestEnv::new();
        env.declare_root();
        env.write_actions("next.actions", "");
        env.write_text(
            &format!("plans/{ROOT_ID}/phone.ics"),
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Phone//EN\r\nBEGIN:VEVENT\r\nUID:phone-dentist@example.com\r\nDTSTAMP:20261201T000000Z\r\nSUMMARY:Dentist\r\nDTSTART:20270105T120000\r\nDTEND:20270105T130000\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n",
        );
        sync(&env, zone);
        assert!(
            actions(&env).contains("@2027-01-05T12:00/2027-01-05T13:00 "),
            "TZ={zone}: {}",
            actions(&env)
        );
        sync(&env, zone);
        let event =
            std::fs::read_to_string(env.data_dir.join(format!("plans/{ROOT_ID}/phone.ics")))
                .unwrap();
        assert_unzoned(&event, name, "DTSTART", "20270105T120000");
        assert_idle(&env, zone);
    }
}

#[test]
fn a_phone_one_off_is_taken_in_in_its_written_frame_on_any_machine() {
    let cases = [
        (
            "DTSTART:20270105T170000Z\r\nDTEND:20270105T180000Z",
            "@2027-01-05T17:00Z/2027-01-05T18:00Z ",
        ),
        (
            "DTSTART:20270105T120000\r\nDTEND:20270105T130000",
            "@2027-01-05T12:00/2027-01-05T13:00 ",
        ),
        (
            "DTSTART;VALUE=DATE:20270105\r\nDTEND;VALUE=DATE:20270107",
            "@2027-01-05/2027-01-06 ",
        ),
    ];
    for (zone, _) in ZONES {
        for (block, written) in cases {
            let env = TestEnv::new();
            env.declare_root();
            env.write_actions("next.actions", "");
            let path = env.data_dir.join(format!("plans/{ROOT_ID}/phone.ics"));
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(
                &path,
                format!(
                    "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:phone@example\r\nSUMMARY:Dentist\r\n{block}\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
                ),
            )
            .unwrap();
            sync(&env, zone);
            assert!(
                actions(&env).contains(written),
                "TZ={zone} {block}: {}",
                actions(&env)
            );
            // A floating time goes back to the calendar in the host's zone.
            sync(&env, zone);
            assert_idle(&env, zone);
        }
    }
}

#[test]
fn a_one_off_keeps_its_wall_time_when_the_host_zone_changes() {
    for (from, to) in [
        ("America/Los_Angeles", "America/New_York"),
        ("US/Pacific", "America/Los_Angeles"),
    ] {
        let block = "2027-01-05T12:00/2027-01-05T13:00";
        let (env, path) = pushed("vevent", from, block);

        sync(&env, to);

        assert!(
            actions(&env).contains(&format!("@{block} ")),
            "{from} to {to}: {}",
            actions(&env)
        );
        let event = std::fs::read_to_string(&path).unwrap();
        assert_unzoned(&event, Some(to), "DTSTART", "20270105T120000");
        assert_unzoned(&event, Some(to), "DTEND", "20270105T130000");
        assert!(!event.contains(&format!("TZID:{from}\r\n")), "{event}");
        assert_idle(&env, to);
    }
}

#[test]
fn an_unzoned_one_off_held_in_another_form_is_rewritten_in_the_host_zone() {
    let zone = "America/Los_Angeles";
    // 12:00 and 13:00 on the host, written floating, in UTC and in New York.
    for (start, end) in [
        ("DTSTART:20270105T120000", "DTEND:20270105T130000"),
        ("DTSTART:20270105T200000Z", "DTEND:20270105T210000Z"),
        (
            "DTSTART;TZID=America/New_York:20270105T150000",
            "DTEND;TZID=America/New_York:20270105T160000",
        ),
    ] {
        let block = "2027-01-05T12:00/2027-01-05T13:00";
        let (env, path) = pushed("vevent", zone, block);
        let event = std::fs::read_to_string(&path)
            .unwrap()
            .replace(&format!("DTSTART;TZID={zone}:20270105T120000"), start)
            .replace(&format!("DTEND;TZID={zone}:20270105T130000"), end);
        assert!(event.contains(start), "{event}");
        std::fs::write(&path, event).unwrap();

        sync(&env, zone);

        assert!(
            actions(&env).contains(&format!("@{block} ")),
            "{start}: {}",
            actions(&env)
        );
        let event = std::fs::read_to_string(&path).unwrap();
        assert_unzoned(&event, Some(zone), "DTSTART", "20270105T120000");
        assert_unzoned(&event, Some(zone), "DTEND", "20270105T130000");
        assert_idle(&env, zone);
    }
}

#[test]
fn a_dated_one_off_held_as_a_time_is_rewritten_as_a_date() {
    let zone = "America/Los_Angeles";
    let (env, path) = pushed("vevent", zone, "2027-01-05");
    let event = std::fs::read_to_string(&path).unwrap();
    assert!(event.contains("DTSTART;VALUE=DATE:20270105\r\n"), "{event}");
    // Midnight on the host, as a calendar might write an all-day block.
    std::fs::write(
        &path,
        event.replace(
            "DTSTART;VALUE=DATE:20270105\r\n",
            "DTSTART:20270105T080000Z\r\n",
        ),
    )
    .unwrap();

    sync(&env, zone);

    assert!(actions(&env).contains("@2027-01-05 "), "{}", actions(&env));
    let event = std::fs::read_to_string(&path).unwrap();
    assert!(event.contains("DTSTART;VALUE=DATE:20270105\r\n"), "{event}");
    assert_idle(&env, zone);
}
