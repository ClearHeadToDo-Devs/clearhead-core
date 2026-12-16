//! `clearhead rename charter`: a charter takes a new alias and every piece
//! follows, files, calendar collections and references (=rename-charter).
//! Which references change is Core's promise (clearhead-core
//! tests/charter_rename.rs); these tests cover where things move.
mod common;
use common::{TestEnv, snapshot_tree};
use std::fs;

fn charter(n: u8, alias: &str, extra: &str) -> String {
    format!(
        "---\nid: 01a27e10-0000-7000-8000-0000000000{n:02}\nalias: {alias}\n{extra}---\n# Charter {n}\n"
    )
}

/// Every file under the data root, relative, so a test states the whole
/// layout after a rename.
fn files(env: &TestEnv) -> Vec<String> {
    snapshot_tree(&env.data_dir)
        .into_iter()
        .filter(|(_, bytes)| bytes.is_some())
        .map(|(path, _)| path.display().to_string())
        .collect()
}

fn read(env: &TestEnv, path: &str) -> String {
    fs::read_to_string(env.data_dir.join(path)).unwrap()
}

fn rename(env: &TestEnv, args: &[&str]) -> assert_cmd::assert::Assert {
    env.command()
        .args(["rename", "charter"])
        .args(args)
        .assert()
}

#[test]
fn a_flat_charter_rename_moves_every_file_and_sidecar() {
    let env = TestEnv::new();
    env.write_text("charters/side.md", &charter(5, "side", ""));
    env.write_text(
        "charters/side.actions",
        "[ ] Open step\n#01a27e10-0000-7000-8000-000000000105\n",
    );
    env.write_text(
        "charters/side.completed.actions",
        "[x] Done step %2026-12-01T09:00\n#01a27e10-0000-7000-8000-000000000106\n",
    );
    env.write_text(
        "charters/side.habits.actions",
        "[ ] Weekly review @2026-12-14T09:00/2026-12-14T10:00 R:FREQ=WEEKLY\n#01a27e10-0000-7000-8000-000000000107\n",
    );
    env.write_text("charters/.side.json", "{}");
    env.write_text("charters/.side.completed.json", "{}");

    rename(&env, &["side", "aside"]).success();

    assert_eq!(
        files(&env),
        [
            "charters/.aside.completed.json",
            "charters/.aside.json",
            "charters/aside.actions",
            "charters/aside.completed.actions",
            "charters/aside.habits.actions",
            "charters/aside.md",
        ]
    );
    assert_eq!(read(&env, "charters/aside.md"), charter(5, "aside", ""));
}

#[test]
fn a_directory_charter_rename_moves_its_directory_and_every_reference_follows() {
    let env = TestEnv::new();
    env.write_text("charters/work/README.md", &charter(2, "work", ""));
    env.write_text(
        "charters/work/next.actions",
        "[ ] Ship =ship\n#01a27e10-0000-7000-8000-000000000102\n",
    );
    env.write_text("charters/work/feature.md", &charter(3, "feature", ""));
    env.write_text("charters/work/notes.txt", "kept as is\n");
    env.write_text(
        "charters/other.actions",
        "[ ] Linked *work\n#01a27e10-0000-7000-8000-000000000104\n",
    );

    rename(&env, &["work", "job"]).success();

    assert_eq!(
        files(&env),
        [
            "charters/job/README.md",
            "charters/job/feature.md",
            "charters/job/next.actions",
            "charters/job/notes.txt",
            "charters/other.actions",
        ]
    );
    assert_eq!(read(&env, "charters/job/README.md"), charter(2, "job", ""));
    assert!(read(&env, "charters/other.actions").starts_with("[ ] Linked *job\n"));
    env.command()
        .args(["doctor"])
        .assert()
        .stdout(predicates::str::contains("0 violation(s)"));
}

#[test]
fn the_calendar_collections_of_the_charter_and_its_subcharters_move_with_it() {
    let env = TestEnv::new();
    env.write_text("charters/work/README.md", &charter(2, "work", ""));
    env.write_text(
        "charters/work/feature/README.md",
        &charter(3, "feature", ""),
    );
    env.write_text("plans/work/a.ics", &TestEnv::ics_content(&["A"]));
    env.write_text("plans/work/displayname", "work");
    env.write_text("plans/work-feature/b.ics", &TestEnv::ics_content(&["B"]));
    env.write_text("plans/other/c.ics", &TestEnv::ics_content(&["C"]));

    rename(&env, &["work", "job"])
        .success()
        .stdout(predicates::str::contains("plans/work → plans/job"))
        .stdout(predicates::str::contains(
            "plans/work-feature → plans/job-feature",
        ));

    let plans: Vec<String> = files(&env)
        .into_iter()
        .filter(|path| path.starts_with("plans/"))
        .collect();
    assert_eq!(
        plans,
        [
            "plans/job/a.ics",
            "plans/job/displayname",
            "plans/job-feature/b.ics",
            "plans/job-feature/displayname",
            "plans/other/c.ics",
        ]
    );
    assert!(!env.data_dir.join("plans/work").exists());
    // Calendar clients read the collection's name from its displayname.
    assert_eq!(read(&env, "plans/job/displayname"), "job");
}

#[test]
fn renaming_the_root_moves_nothing() {
    let env = TestEnv::new();
    env.write_text("charters/README.md", &charter(1, "home", ""));
    env.write_text(
        "charters/next.actions",
        "[ ] Root task\n#01a27e10-0000-7000-8000-000000000101\n",
    );
    env.write_text("plans/next/a.ics", &TestEnv::ics_content(&["A"]));

    rename(&env, &["home", "base"]).success();

    assert_eq!(
        files(&env),
        [
            "charters/README.md",
            "charters/next.actions",
            "plans/next/a.ics"
        ]
    );
    assert_eq!(read(&env, "charters/README.md"), charter(1, "base", ""));
}

#[test]
fn a_rename_onto_an_existing_collection_is_refused_and_writes_nothing() {
    let env = TestEnv::new();
    env.write_text("charters/work/README.md", &charter(2, "work", ""));
    env.write_text("plans/work/a.ics", &TestEnv::ics_content(&["A"]));
    env.write_text("plans/job/stray.ics", &TestEnv::ics_content(&["Stray"]));
    let before = snapshot_tree(&env.data_dir);

    rename(&env, &["work", "job"])
        .failure()
        .stderr(predicates::str::contains("plans/job/stray.ics"));

    assert_eq!(snapshot_tree(&env.data_dir), before);
}

#[test]
fn a_dry_run_names_the_moves_and_writes_nothing() {
    let env = TestEnv::new();
    env.write_text("charters/side.md", &charter(5, "side", ""));
    env.write_text("charters/side.actions", "");
    let before = snapshot_tree(&env.data_dir);

    rename(&env, &["side", "aside", "--dry-run"])
        .success()
        .stdout(predicates::str::contains(
            "charters/side.md → charters/aside.md",
        ));

    assert_eq!(snapshot_tree(&env.data_dir), before);
}
