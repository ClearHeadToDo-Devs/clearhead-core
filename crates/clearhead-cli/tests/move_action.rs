//! `clearhead move action`: root actions change charter, all or nothing, with
//! their children, notes and sidecar state (=move-action-between-charters).
mod common;
use common::{TestEnv, charter_id, snapshot_tree};
use std::fs;

use clearhead_cli::filesystem::calendar::sync_calendar_with_component;
use clearhead_core::PlanComponentKind;

const SHIP: &str = "01a27e20-0000-7000-8000-000000000001";
const STEP: &str = "01a27e20-0000-7000-8000-000000000002";
const STAY: &str = "01a27e20-0000-7000-8000-000000000003";
const LATER: &str = "01a27e20-0000-7000-8000-000000000004";
const MEET: &str = "01a27e20-0000-7000-8000-000000000005";
const OTHER: &str = "01a27e20-0000-7000-8000-000000000006";
const FAR: &str = "01a27e20-0000-7000-8000-000000000007";

fn charter(name: &str) -> String {
    format!(
        "---\nid: {}\nalias: {name}\n---\n# {name}\n",
        charter_id(name)
    )
}

/// A workspace with two charters, `work` (holding a root with a child and a
/// bystander) and `review` (empty), plus sidecar state for the moving tree.
fn workspace() -> TestEnv {
    let env = TestEnv::new();
    env.write_text(
        "charters/README.md",
        &format!(
            "---\nid: {}\nalias: workspace\n---\n# Root\n",
            common::ROOT_ID
        ),
    );
    env.write_text("charters/work.md", &charter("work"));
    env.write_text("charters/review.md", &charter("review"));
    env.write_text(
        "charters/work.actions",
        &format!(
            "[ ] Ship =ship #{SHIP}\n> [ ] Step #{STEP}\n[ ] Stay #{STAY}\n[ ] Later #{LATER}\n< workspace/work/ship\n"
        ),
    );
    env.write_text("charters/review.actions", "");
    env.write_text(
        "charters/.work.json",
        &format!(
            r#"{{"actions":{{"{SHIP}":{{"created":"2026-12-01T09:00:00Z"}},"{STEP}":{{"created":"2026-12-01T09:01:00Z"}},"{STAY}":{{"created":"2026-12-01T09:02:00Z"}}}},"notes":{{"{SHIP}":[{{"at":"2026-12-02T10:00:00Z","text":"kept with ship"}}],"{STEP}":[{{"at":"2026-12-02T10:01:00Z","text":"kept with step"}}],"{STAY}":[{{"at":"2026-12-02T10:02:00Z","text":"stays"}}]}}}}"#
        ),
    );
    env
}

fn read(env: &TestEnv, path: &str) -> String {
    fs::read_to_string(env.data_dir.join(path)).unwrap_or_default()
}

fn mv(env: &TestEnv, args: &[&str]) -> assert_cmd::assert::Assert {
    env.command().args(["move", "action"]).args(args).assert()
}

/// Doctor's findings as a set of lines, without the counts a move changes by
/// design (how many open actions a charter holds).
fn doctor(env: &TestEnv) -> std::collections::BTreeSet<String> {
    let output = env.command().arg("doctor").output().unwrap();
    String::from_utf8_lossy(&output.stdout)
        .lines()
        .filter(|line| {
            ![
                "checked ",
                "warnings (",
                "violation(s)",
                "hidden from engagement",
            ]
            .iter()
            .any(|skip| line.contains(skip))
        })
        .filter(|line| !line.contains("new-charter-open-actions"))
        .map(str::to_owned)
        .collect()
}

#[test]
fn a_root_moves_with_its_children_notes_and_sidecar_state() {
    let env = workspace();
    mv(&env, &["ship", "--to", "review"]).success();

    let review = read(&env, "charters/review.actions");
    assert!(review.contains(&format!("#{SHIP}")), "{review}");
    assert!(review.contains(&format!("#{STEP}")), "{review}");
    assert!(
        review.contains(">[ ] Step"),
        "child stays a child: {review}"
    );
    let work = read(&env, "charters/work.actions");
    assert!(work.contains(&format!("#{STAY}")) && !work.contains("[ ] Ship"));
    assert!(!work.contains(&format!("#{STEP}")));

    let moved = read(&env, "charters/.review.json");
    for text in [SHIP, STEP, "kept with ship", "kept with step"] {
        assert!(moved.contains(text), "{text} missing from {moved}");
    }
    assert!(moved.contains("\"created\""), "created survives: {moved}");
    let left = read(&env, "charters/.work.json");
    assert!(left.contains(STAY) && left.contains("stays"));
    for text in [SHIP, STEP, "kept with"] {
        assert!(!left.contains(text), "{text} still in {left}");
    }
}

#[test]
fn a_path_predecessor_still_names_the_moved_action() {
    let env = workspace();
    mv(&env, &["ship", "--to", "review"]).success();
    let work = read(&env, "charters/work.actions");
    assert!(!work.contains("work/ship"), "{work}");
    assert!(work.contains(&format!("#{SHIP}")), "{work}");
}

#[test]
fn doctor_finds_nothing_new_after_a_move() {
    let env = workspace();
    let before = doctor(&env);
    mv(&env, &["ship", "--to", "review"]).success();
    let after = doctor(&env);
    assert!(
        after.is_subset(&before),
        "new findings: {:?}",
        after.difference(&before)
    );
}

#[test]
fn dry_run_shows_the_move_and_writes_nothing() {
    let env = workspace();
    let before = snapshot_tree(&env.data_dir);
    mv(&env, &["ship", "--to", "review", "--dry-run"])
        .success()
        .stdout(predicates::str::contains("Would move"))
        .stdout(predicates::str::contains("Ship"));
    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn a_child_is_refused_unless_asked_to_become_a_root_and_nothing_moves() {
    let env = workspace();
    let before = snapshot_tree(&env.data_dir);
    // One bad name among good ones: all or nothing.
    mv(&env, &["ship", &format!("#{STEP}"), "--to", "review"])
        .failure()
        .stderr(predicates::str::contains("--as-root"));
    assert_eq!(snapshot_tree(&env.data_dir), before);

    mv(&env, &[&format!("#{STEP}"), "--to", "review", "--as-root"]).success();
    let review = read(&env, "charters/review.actions");
    assert!(
        review.starts_with("[ ] Step"),
        "child becomes a root: {review}"
    );
    assert!(read(&env, "charters/work.actions").contains(&format!("#{SHIP}")));
}

#[test]
fn a_dated_actions_event_follows_without_a_duplicate() {
    let env = workspace();
    env.write_text("charters/.work.json", "{}");
    env.write_text(
        "charters/work.actions",
        &format!("[ ] Meet @2027-01-05T09:00Z #{MEET}\n"),
    );
    sync_calendar_with_component(&env.data_dir, None, PlanComponentKind::VEvent).unwrap();
    let event = |name: &str| {
        env.data_dir
            .join("plans")
            .join(charter_id(name))
            .join(format!("{MEET}.ics"))
    };
    assert!(event("work").exists(), "fixture: sync mirrors the action");
    let before = doctor(&env);

    mv(&env, &[&format!("#{MEET}"), "--to", "review"]).success();
    assert!(event("review").exists() && !event("work").exists());
    let after = doctor(&env);
    assert!(
        after.is_subset(&before),
        "new findings: {:?}",
        after.difference(&before)
    );

    sync_calendar_with_component(&env.data_dir, None, PlanComponentKind::VEvent).unwrap();
    let count = snapshot_tree(&env.data_dir)
        .keys()
        .filter(|path| path.extension().is_some_and(|ext| ext == "ics"))
        .count();
    assert_eq!(count, 1, "one event, not a copy in each collection");
    assert!(event("review").exists());
    assert!(read(&env, "charters/review.actions").contains(&format!("#{MEET}")));
    assert!(!read(&env, "charters/work.actions").contains(MEET));
}

/// The workspace above with a second one attached, which has the charter `far`.
fn attached() -> (TestEnv, std::path::PathBuf) {
    let env = workspace();
    let other = env.data_dir.parent().unwrap().join("other");
    fs::create_dir_all(other.join("charters")).unwrap();
    for (path, text) in [
        ("workspace.json", r#"{"workspace_name":"other"}"#.to_owned()),
        (
            "charters/README.md",
            format!("---\nid: {OTHER}\nalias: other\n---\n# Other\n"),
        ),
        (
            "charters/far.md",
            format!("---\nid: {FAR}\nalias: far\nparent: other\n---\n# Far\n"),
        ),
        ("charters/far.actions", String::new()),
    ] {
        fs::write(other.join(path), text).unwrap();
    }
    env.write_config(&format!(
        r#"{{"additional_workspaces":["{}"]}}"#,
        other.display()
    ));
    (env, other)
}

#[test]
fn a_tree_moves_to_an_attached_workspace_and_back_with_its_notes_and_sidecar_state() {
    let (env, other) = attached();
    // `Later` waits on it by path, so the two move together.
    let (ship, later) = (format!("#{SHIP}"), format!("#{LATER}"));
    mv(&env, &[&ship, &later, "--to", "far"]).success();
    let there = fs::read_to_string(other.join("charters/far.actions")).unwrap();
    assert!(there.contains(SHIP) && there.contains(STEP) && there.contains(LATER));
    assert!(
        there.contains(&format!("<#{SHIP}")) || there.contains(&format!("< #{SHIP}")),
        "the path between them still names it: {there}"
    );
    let sidecar = fs::read_to_string(other.join("charters/.far.json")).unwrap();
    assert!(sidecar.contains("kept with ship") && sidecar.contains("kept with step"));
    let sidecar: serde_json::Value = serde_json::from_str(&sidecar).unwrap();
    let created = sidecar["actions"][STEP]["created"].as_str().unwrap();
    assert_eq!(
        chrono::DateTime::parse_from_rfc3339(created).unwrap(),
        chrono::DateTime::parse_from_rfc3339("2026-12-01T09:01:00Z").unwrap()
    );
    let here = read(&env, "charters/work.actions");
    assert!(here.contains(STAY) && !here.contains(SHIP) && !here.contains(LATER));
    assert!(!read(&env, "charters/.work.json").contains("kept with"));

    mv(&env, &[&ship, &later, "--to", "review"]).success();
    assert!(read(&env, "charters/review.actions").contains(STEP));
    assert!(read(&env, "charters/.review.json").contains("kept with step"));
    assert!(
        !fs::read_to_string(other.join("charters/far.actions"))
            .unwrap()
            .contains(SHIP)
    );
}

#[test]
fn a_move_that_would_leave_a_link_between_workspaces_is_refused_and_nothing_moves() {
    let (env, other) = attached();
    let before = (snapshot_tree(&env.data_dir), snapshot_tree(&other));
    // One that stays waits on it; then it waits on one that stays.
    for (id, waits, on) in [(SHIP, "Later", "Ship"), (LATER, "Later", "Ship")] {
        for dry_run in [&["--dry-run"][..], &[]] {
            let id = format!("#{id}");
            let mut args = vec![id.as_str(), "--to", "far"];
            args.extend(dry_run);
            mv(&env, &args)
                .failure()
                .stderr(predicates::str::contains(format!(
                    "'{waits}' waits on '{on}'"
                )));
        }
    }
    assert!(before == (snapshot_tree(&env.data_dir), snapshot_tree(&other)));
}

#[test]
fn an_action_with_a_calendar_event_stays_in_its_workspace() {
    let (env, other) = attached();
    let sidecar = read(&env, "charters/.work.json").replace(
        r#""2026-12-01T09:02:00Z""#,
        r#""2026-12-01T09:02:00Z","plan":{"uid":"an-event"}"#,
    );
    env.write_text("charters/.work.json", &sidecar);
    let before = (snapshot_tree(&env.data_dir), snapshot_tree(&other));
    mv(&env, &[&format!("#{STAY}"), "--to", "far"])
        .failure()
        .stderr(predicates::str::contains("'Stay' has a calendar event"));
    assert!(before == (snapshot_tree(&env.data_dir), snapshot_tree(&other)));
}

#[test]
fn a_workspace_attached_to_itself_by_another_path_is_still_one() {
    let env = workspace();
    let roundabout = env.data_dir.join("charters/..");
    env.write_config(&format!(
        r#"{{"additional_workspaces":["{}"]}}"#,
        roundabout.display()
    ));
    clearhead_cli::filesystem::move_actions(
        &env.data_dir,
        &roundabout,
        &[SHIP.parse().unwrap()],
        charter_id("review").parse().unwrap(),
        false,
        false,
    )
    .unwrap();
    assert!(read(&env, "charters/review.actions").contains(SHIP));
    assert!(!read(&env, "charters/work.actions").contains(&format!("[ ] Ship =ship #{SHIP}")));
    assert!(read(&env, "charters/work.actions").contains(LATER));
}

#[cfg(unix)]
#[test]
fn a_move_that_cannot_finish_leaves_both_workspaces_as_they_were() {
    use std::os::unix::fs::PermissionsExt;
    let (env, other) = attached();
    let before = (snapshot_tree(&env.data_dir), snapshot_tree(&other));
    let charters = env.data_dir.join("charters");
    let mode = |mode| fs::set_permissions(&charters, fs::Permissions::from_mode(mode)).unwrap();
    mode(0o555);
    let writable = fs::write(charters.join("probe"), "").is_ok(); // root ignores the mode
    let _ = fs::remove_file(charters.join("probe"));
    let result = mv(&env, &[&format!("#{STAY}"), "--to", "far"]);
    mode(0o755);
    if !writable {
        result.failure();
        assert!(before == (snapshot_tree(&env.data_dir), snapshot_tree(&other)));
    }
}
