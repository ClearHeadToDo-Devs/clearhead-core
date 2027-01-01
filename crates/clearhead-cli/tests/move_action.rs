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
