mod common;
use common::TestEnv;
use predicates::prelude::*;
use std::fs;

#[test]
fn test_read_acts_with_default_file() {
    let env = TestEnv::new();
    env.write_actions("next.actions", "[ ] Test task");
    env.command()
        .arg("read")
        .arg("actions")
        .assert()
        .success()
        .stdout(predicate::str::contains("Test task"));
}

#[test]
fn test_read_acts_specific_file() {
    let env = TestEnv::new();
    env.write_actions("work.actions", "[-] In progress task");
    let work_path = env.data_dir.join("charters").join("work.actions");
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--file")
        .arg(work_path)
        .assert()
        .success()
        .stdout(predicate::str::contains("In progress task"));
}

#[test]
fn test_read_acts_open_only_filters_closed_states_in_open_file() {
    let env = TestEnv::new();
    env.write_actions(
        "work.actions",
        "[ ] Open task\n[x] Done task\n[_] Cancelled task",
    );
    let work_path = env.data_dir.join("charters").join("work.actions");
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--open-only")
        .arg("--file")
        .arg(work_path)
        .assert()
        .success()
        .stdout(predicate::str::contains("Open task"))
        .stdout(predicate::str::contains("Done task").not())
        .stdout(predicate::str::contains("Cancelled task").not());
}

#[test]
fn test_show_act_resolves_by_name() {
    let env = TestEnv::new();
    env.write_actions("work.actions", "[ ] Inspect CLI $Useful detail$ +cli");
    let work_path = env.data_dir.join("charters").join("work.actions");
    env.command()
        .arg("show")
        .arg("action")
        .arg("Inspect")
        .arg("--file")
        .arg(work_path)
        .assert()
        .success()
        .stdout(predicate::str::contains("Inspect CLI"))
        .stdout(predicate::str::contains("description:"));
}

#[test]
fn test_read_acts_json_format() {
    let env = TestEnv::new();
    env.write_actions("test.actions", "[x] Test $with description$ !1 +context");
    let test_path = env.data_dir.join("charters").join("test.actions");
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--format")
        .arg("json")
        .arg("--file")
        .arg(&test_path)
        .assert()
        .success()
        // `json` is an alias for the json-ld output mode.
        .stdout(predicate::str::contains("\"name\""))
        .stdout(predicate::str::contains("Test"));
}

#[test]
fn test_read_acts_with_hierarchy() {
    let env = TestEnv::new();
    env.write_actions("test.actions", "[x] Parent\n>[ ] Child\n>>[ ] Grandchild");
    let test_path = env.data_dir.join("charters").join("test.actions");
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--file")
        .arg(test_path)
        .assert()
        .success()
        .stdout(predicate::str::contains("Parent"))
        .stdout(predicate::str::contains("Child"))
        .stdout(predicate::str::contains("Grandchild"));
}

#[test]
fn test_format_style_flags() {
    let env = TestEnv::new();
    env.write_actions("compact.actions", "[ ] Root\n>[ ] Child");
    let compact_path = env.data_dir.join("charters").join("compact.actions");
    env.command()
        .arg("format")
        .arg("file")
        .arg(&compact_path)
        .arg("--style")
        .arg("compact")
        .arg("--indent-width")
        .arg("2")
        .assert()
        .success()
        .stdout(predicate::str::contains(">[ ] Child"));
    env.write_actions("list.actions", "[ ] Root $ Desc $");
    let list_path = env.data_dir.join("charters").join("list.actions");
    env.command()
        .arg("format")
        .arg("file")
        .arg(&list_path)
        .arg("--style")
        .arg("list")
        .arg("--indent-width")
        .arg("4")
        .assert()
        .success()
        // Description hugs its $ markers (icon->value compact, like !1/#id); the
        // spaced input `$ Desc $` normalises to `$Desc$`.
        .stdout(predicate::str::contains("$Desc$"));
    env.command()
        .arg("format")
        .arg("file")
        .arg(&compact_path)
        .arg("--indent-style")
        .arg("tabs")
        .arg("--indent-width")
        .arg("1")
        .assert()
        .success()
        .stdout(predicate::str::contains(">[ ] Child"));
}

#[test]
fn test_json_output_validates_against_schema() {
    let env = TestEnv::new();
    env.write_actions(
        "test.actions",
        "[x] Parent task $description$ !1 +work,urgent\n> [ ] Child task\n>> [-] Grandchild task",
    );
    let test_path = env.data_dir.join("charters").join("test.actions");
    let output = env
        .command()
        .arg("read")
        .arg("actions")
        .arg("--format")
        .arg("json-ld")
        .arg("--file")
        .arg(&test_path)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    let json_str = String::from_utf8(output).expect("Invalid UTF-8");
    let json_value: serde_json::Value = serde_json::from_str(&json_str).expect("Invalid JSON");
    // read actions emits a JSON-LD document: an object carrying @context and a @graph array of nodes.
    assert!(
        json_value.is_object(),
        "Expected a JSON-LD document object from read actions"
    );
    assert!(
        json_value
            .get("@graph")
            .and_then(|g| g.as_array())
            .is_some(),
        "Expected a @graph array in the JSON-LD document",
    );
    assert!(json_str.contains("Parent task"));
}

#[test]
fn test_add_action_defaults_to_only_charter() {
    let env = TestEnv::new();
    env.write_actions("work.actions", "[ ] Existing work\n");

    env.command()
        .arg("add")
        .arg("action")
        .arg("New task")
        .assert()
        .success()
        .stdout(predicate::str::contains(r#""kind":"added""#));

    let content = fs::read_to_string(env.data_dir.join("charters").join("work.actions")).unwrap();
    assert!(content.contains("[ ] Existing work"));
    assert!(content.contains("[ ] New task"));
}

#[test]
fn test_add_action_into_a_new_charter_names_the_activation_command() {
    // `add charter` writes state New (specifications/charters.md); an Action
    // landing there is hidden from engagement until the charter is
    // activated, so the CLI must say so and name the exact command.
    let env = TestEnv::new();
    let created = env
        .command()
        .args([
            "add",
            "charter",
            "Someday Work; $(echo unsafe)",
            "--alias",
            "someday",
        ])
        .assert()
        .success();
    let result: serde_json::Value = serde_json::from_slice(&created.get_output().stdout).unwrap();
    let id = result["id"]
        .as_str()
        .unwrap()
        .trim_start_matches("urn:uuid:");
    let command = format!("clearhead update charter urn:uuid:{id} --state active");

    env.command()
        .args(["add", "action", "Not yet", "--charter", "someday"])
        .assert()
        .success()
        .stderr(
            predicate::str::contains("Charter 'someday' is New")
                .and(predicate::str::contains(command.clone())),
        );

    env.command()
        .args(["add", "action", "Not yet either", "--file"])
        .arg(env.data_dir.join("charters/someday.actions"))
        .assert()
        .success()
        .stderr(
            predicate::str::contains("Charter 'someday' is New")
                .and(predicate::str::contains(command)),
        );

    // A shell-quoted title arrives as one argument; the full title must still
    // resolve even though the generated copyable command prefers the UUID.
    env.command()
        .args([
            "update",
            "charter",
            "Someday Work; $(echo unsafe)",
            "--state",
            "active",
        ])
        .assert()
        .success();
}

#[test]
fn test_add_action_defaults_to_existing_default_file() {
    let env = TestEnv::new();
    env.write_actions("next.actions", "[ ] Existing root task\n");

    env.command()
        .arg("add")
        .arg("action")
        .arg("New root task")
        .assert()
        .success()
        .stdout(predicate::str::contains(r#""kind":"added""#));

    let content = fs::read_to_string(env.data_dir.join("charters").join("next.actions")).unwrap();
    assert!(content.contains("[ ] Existing root task"));
    assert!(content.contains("[ ] New root task"));
}

#[test]
fn test_add_action_without_config_lands_in_root_next_actions() {
    // Spec: `default_file` defaults to `next.actions`, resolved from the
    // workspace's `charters/` directory; `inbox.actions` is an ordinary
    // charter. With two charters present the sole-charter shortcut doesn't
    // apply, so only the default can pick the target.
    let env = TestEnv::new();
    env.command().args(["init", "--user"]).assert().success();
    env.write_actions("inbox.actions", "[ ] Existing inbox task\n");

    env.command()
        .args(["add", "action", "x"])
        .assert()
        .success();

    let charters = env.data_dir.join("charters");
    let root = fs::read_to_string(charters.join("next.actions")).unwrap();
    assert!(root.contains("[ ] x"));
    let inbox = fs::read_to_string(charters.join("inbox.actions")).unwrap();
    assert!(!inbox.contains("[ ] x"));
}

#[test]
fn test_add_action_prints_full_distinct_ids_for_back_to_back_adds() {
    // UUIDv7 ids minted within a minute share their first 8 hex digits, so a
    // truncated id would print identically for both adds.
    let env = TestEnv::new();
    env.write_actions("next.actions", "[ ] Existing root task\n");

    let added_id = |name: &str| {
        let output = env
            .command()
            .args(["add", "action", name])
            .output()
            .unwrap();
        assert!(output.status.success());
        let stdout = String::from_utf8(output.stdout).unwrap();
        let value: serde_json::Value = serde_json::from_str(stdout.trim())
            .unwrap_or_else(|_| panic!("expected JSON confirmation in {stdout:?}"));
        assert_eq!(value["kind"], "added");
        let id = value["id"]
            .as_str()
            .unwrap_or_else(|| panic!("missing id in {value:?}"))
            .trim_start_matches("urn:uuid:");
        uuid::Uuid::parse_str(id).unwrap_or_else(|_| panic!("expected a full UUID in {id:?}"))
    };

    assert_ne!(added_id("First"), added_id("Second"));
}

#[test]
fn test_add_child_inserts_after_parent_descendants_before_next_root() {
    let env = TestEnv::new();
    let path = env.data_dir.join("charters/work.actions");
    env.write_actions(
        "work.actions",
        "[ ] First root #019f733d-45b2-7f21-bcad-5610887b7230\n> [ ] Existing child #019f733d-45c2-7dd2-91dc-8631f33c6b77\n[ ] Second root #019f733d-45d2-7dd2-91dc-8631f33c6b77\n",
    );

    env.command()
        .arg("add")
        .arg("action")
        .arg("New child")
        .arg("--parent")
        .arg("First root")
        .arg("--file")
        .arg(&path)
        .assert()
        .success();

    let actions = clearhead_cli::filesystem::read_actions(&path).unwrap();
    let names: Vec<_> = actions.iter().map(|action| action.name.as_str()).collect();
    assert_eq!(
        names,
        ["First root", "Existing child", "New child", "Second root"]
    );
    assert_eq!(actions[2].parent_id, Some(actions[0].id));
    assert!(actions[3].parent_id.is_none());
}

#[test]
fn test_add_and_update_action_predecessors() {
    let env = TestEnv::new();
    let path = env.data_dir.join("charters/work.actions");
    env.write_actions(
        "work.actions",
        "[ ] Foundation #019f733d-45b2-7f21-bcad-5610887b7230\n",
    );

    env.command()
        .arg("add")
        .arg("action")
        .arg("Dependent")
        .arg("--predecessor")
        .arg("Foundation")
        .arg("--predecessor")
        .arg("external gate")
        .arg("--file")
        .arg(&path)
        .assert()
        .success();

    let actions = clearhead_cli::filesystem::read_actions(&path).unwrap();
    let dependent = actions
        .iter()
        .find(|action| action.name == "Dependent")
        .unwrap();
    let refs: Vec<_> = dependent
        .predecessors
        .as_ref()
        .unwrap()
        .iter()
        .map(|predecessor| predecessor.raw_ref.as_str())
        .collect();
    assert_eq!(refs, ["Foundation", "external gate"]);

    env.command()
        .arg("update")
        .arg("action")
        .arg("Dependent")
        .arg("--predecessor")
        .arg("019f733d-45b2-7f21-bcad-5610887b7230")
        .arg("--file")
        .arg(&path)
        .assert()
        .success();

    let actions = clearhead_cli::filesystem::read_actions(&path).unwrap();
    let dependent = actions
        .iter()
        .find(|action| action.name == "Dependent")
        .unwrap();
    let predecessors = dependent.predecessors.as_ref().unwrap();
    assert_eq!(predecessors.len(), 1);
    assert_eq!(
        predecessors[0].raw_ref,
        "019f733d-45b2-7f21-bcad-5610887b7230"
    );
}

#[test]
fn test_append_description_preserves_the_existing_note_verbatim() {
    let env = TestEnv::new();
    let path = env.data_dir.join("charters/work.actions");
    env.write_actions(
        "work.actions",
        r"[ ] Record resolution $Original note with \$500 budget.$",
    );

    env.command()
        .arg("update")
        .arg("action")
        .arg("Record resolution")
        .arg("--append-description")
        .arg("RESOLVED: stayed under $600.")
        .arg("--file")
        .arg(&path)
        .assert()
        .success();

    let actions = clearhead_cli::filesystem::read_actions(&path).unwrap();
    assert_eq!(
        actions[0].description.as_deref(),
        Some("Original note with $500 budget. RESOLVED: stayed under $600.")
    );
}

#[test]
fn test_update_description_preserves_paragraph_breaks() {
    let env = TestEnv::new();
    let path = env.data_dir.join("charters/work.actions");
    env.write_actions("work.actions", "[ ] Record resolution\n");

    env.command()
        .arg("update")
        .arg("action")
        .arg("Record resolution")
        .arg("--description")
        .arg("first paragraph.\n\nsecond paragraph.")
        .arg("--file")
        .arg(&path)
        .assert()
        .success();

    let actions = clearhead_cli::filesystem::read_actions(&path).unwrap();
    assert_eq!(
        actions[0].description.as_deref(),
        Some("first paragraph.\n\nsecond paragraph.")
    );
    let source = fs::read_to_string(path).unwrap();
    assert!(source.contains("$first paragraph.\n\nsecond paragraph.$"));
}

#[test]
fn test_update_rejects_terminal_state_but_allows_non_terminal() {
    let env = TestEnv::new();
    let path = env.data_dir.join("charters/work.actions");
    env.write_actions("work.actions", "[ ] Task\n");

    // A terminal state is not a field edit: it must go through complete/cancel,
    // which cascade and archive. update refuses it and leaves the file untouched.
    for terminal in ["completed", "cancelled"] {
        env.command()
            .arg("update")
            .arg("action")
            .arg("Task")
            .arg("--state")
            .arg(terminal)
            .arg("--file")
            .arg(&path)
            .assert()
            .failure()
            .stderr(predicate::str::contains("use complete/cancel"));

        let actions = clearhead_cli::filesystem::read_actions(&path).unwrap();
        let task = actions.iter().find(|a| a.name == "Task").unwrap();
        assert_eq!(task.state, clearhead_core::ActionState::NotStarted);
    }

    // A non-terminal transition is an ordinary field edit and still succeeds.
    env.command()
        .arg("update")
        .arg("action")
        .arg("Task")
        .arg("--state")
        .arg("in-progress")
        .arg("--file")
        .arg(&path)
        .assert()
        .success();

    let actions = clearhead_cli::filesystem::read_actions(&path).unwrap();
    let task = actions.iter().find(|a| a.name == "Task").unwrap();
    assert_eq!(task.state, clearhead_core::ActionState::InProgress);
}

#[test]
fn test_delete_reaches_an_action_in_the_completed_file() {
    let env = TestEnv::new();
    let completed = env.data_dir.join("charters/work.completed.actions");
    env.write_actions("work.actions", "[ ] Live\n");
    env.write_actions(
        "work.completed.actions",
        "[x] Archived thing #019f733d-45b2-7f21-bcad-5610887b7230\n",
    );

    // Given only the active file, delete still finds and removes an action that
    // lives in the completed sibling — deletion reaches an action anywhere.
    env.command()
        .arg("delete")
        .arg("action")
        .arg("Archived thing")
        .arg("--file")
        .arg(env.data_dir.join("charters/work.actions"))
        .assert()
        .success()
        .stdout(predicate::str::contains(r#""kind":"deleted""#));

    assert!(
        clearhead_cli::filesystem::read_actions(&completed)
            .unwrap()
            .is_empty(),
        "the completed action should be gone"
    );
    assert_eq!(
        clearhead_cli::filesystem::read_actions(&env.data_dir.join("charters/work.actions"))
            .unwrap()
            .len(),
        1,
        "the active file is untouched"
    );
}

#[test]
fn test_add_action_without_target_errors_when_ambiguous() {
    let env = TestEnv::new();
    env.write_actions("one.actions", "[ ] One\n");
    env.write_actions("two.actions", "[ ] Two\n");

    env.command()
        .arg("add")
        .arg("action")
        .arg("Ambiguous task")
        .assert()
        .failure()
        .stderr(predicate::str::contains(
            "Specify --charter <name> or --file <path>",
        ));
}

#[test]
fn test_complete_command() {
    let env = TestEnv::new();
    let uuid = "019baaec-00b6-7991-be34-94b68212619a";
    env.write_actions("inbox.actions", &format!("[ ] Task to complete #{}", uuid));
    env.command()
        .arg("complete")
        .arg("action")
        .arg(format!("#{uuid}"))
        .assert()
        .success();
    let content = fs::read_to_string(env.data_dir.join("charters").join("inbox.actions")).unwrap();
    assert!(content.contains("[x] Task to complete"));
    assert!(content.contains("%")); // Completed date
}

#[test]
fn test_complete_command_by_name() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "[ ] Unique Task Name");
    env.command()
        .arg("complete")
        .arg("action")
        .arg("Unique Task")
        .assert()
        .success();
    let content = fs::read_to_string(env.data_dir.join("charters").join("inbox.actions")).unwrap();
    assert!(content.contains("[x] Unique Task Name"));
}

#[test]
fn test_complete_command_project_root_next_actions_uses_the_reserved_stem() {
    let env = TestEnv::new();
    let project_root = env.work_dir.join("sample-project");
    let charters_dir = project_root.join(".clearhead").join("charters");
    fs::create_dir_all(&charters_dir).unwrap();

    let next_path = charters_dir.join("next.actions");
    let uuid = "019baaec-00b6-7991-be34-94b68212619b";
    fs::write(&next_path, format!("[ ] Project root task #{}", uuid)).unwrap();

    let mut cmd = env.command();
    cmd.current_dir(&project_root)
        .arg("complete")
        .arg("action")
        .arg(format!("#{uuid}"))
        .arg("--file")
        .arg(&next_path)
        .assert()
        .success();

    // Closure stays in the reserved root anchor and creates no archive.
    assert!(!charters_dir.join("next.completed.actions").exists());
    let content = fs::read_to_string(&next_path).unwrap();
    assert!(content.contains("[x] Project root task"));
    assert!(content.contains(" %"));
    assert!(
        !charters_dir
            .join("sample-project.completed.actions")
            .exists()
    );
    assert!(!charters_dir.join("charters.completed.actions").exists());
}

#[test]
fn test_archive_actions_project_root_next_actions_uses_the_reserved_stem() {
    let env = TestEnv::new();
    let project_root = env.work_dir.join("sample-project");
    let charters_dir = project_root.join(".clearhead").join("charters");
    fs::create_dir_all(&charters_dir).unwrap();

    let next_path = charters_dir.join("next.actions");
    fs::write(&next_path, "[x] Already done").unwrap();

    let mut cmd = env.command();
    cmd.current_dir(&project_root)
        .arg("archive")
        .arg("actions")
        .arg("--file")
        .arg(&next_path)
        .assert()
        .success();

    let completed_path = charters_dir.join("next.completed.actions");
    assert!(
        completed_path.exists(),
        "expected {} to exist",
        completed_path.display()
    );
    let content = fs::read_to_string(&completed_path).unwrap();
    assert!(content.contains("[x] Already done"));
    assert!(
        !content.contains(" %"),
        "storage moves must preserve an absent completion date: {content}"
    );
    assert!(
        !charters_dir
            .join("sample-project.completed.actions")
            .exists()
    );
    assert!(!charters_dir.join("charters.completed.actions").exists());
}

#[test]
fn test_archive_actions_keeps_a_terminal_parent_with_an_open_child() {
    let env = TestEnv::new();
    env.write_actions(
        "inbox.actions",
        "[x] Terminal parent #019f733d-45b2-7f21-bcad-5610887b7230\n> [ ] Open child #019f733d-45c2-7dd2-91dc-8631f33c6b77\n",
    );

    env.command()
        .arg("archive")
        .arg("actions")
        .assert()
        .success()
        .stdout(predicate::str::contains("Nothing to archive."));

    let active = fs::read_to_string(env.data_dir.join("charters/inbox.actions")).unwrap();
    assert!(active.contains("Terminal parent"));
    assert!(active.contains("Open child"));
    assert!(
        !env.data_dir
            .join("charters/inbox.completed.actions")
            .exists()
    );
}

#[test]
fn test_complete_command_already_closed_is_typed_data() {
    // Verb errors are data (query_output.md): with stdout piped, an
    // already-completed target comes back as a branchable JSON result,
    // not stderr prose.
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "[x] Already Done");
    env.command()
        .arg("complete")
        .arg("action")
        .arg("Already Done")
        .assert()
        .failure()
        .stdout(predicate::str::contains(r#""kind":"already-closed""#))
        .stdout(predicate::str::contains(r#""state":"Completed""#));
}

#[test]
fn test_complete_command_unknown_target_is_typed_not_found() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "[ ] Something else");
    env.command()
        .arg("complete")
        .arg("action")
        .arg("urn:uuid:01951111-dead-7000-8000-000000000009")
        .assert()
        .failure()
        .stdout(predicate::str::contains(r#""kind":"not-found""#));
}

#[test]
fn test_read_acts_aggregates_all_files() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "[ ] Inbox task");
    env.write_actions("work.actions", "[ ] Work task");
    let project_dir = env.data_dir.join("charters").join("project1");
    fs::create_dir_all(&project_dir).unwrap();
    fs::write(project_dir.join("next.actions"), "[ ] Project task").unwrap();
    env.command()
        .arg("read")
        .arg("actions")
        .assert()
        .success()
        .stdout(predicate::str::contains("Inbox task"))
        .stdout(predicate::str::contains("Work task"))
        .stdout(predicate::str::contains("Project task"));
}

#[test]
fn test_read_acts_file_flag() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "[ ] Inbox task");
    env.write_actions("work.actions", "[ ] Work task");
    let work_path = env.data_dir.join("charters").join("work.actions");
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--file")
        .arg(&work_path)
        .assert()
        .success()
        .stdout(predicate::str::contains("Work task"))
        .stdout(predicate::str::contains("Inbox task").not());
}

#[test]
fn test_read_acts_skips_hidden_directories() {
    let env = TestEnv::new();
    env.write_actions("inbox.actions", "[ ] Visible task");
    let hidden_dir = env.data_dir.join(".git");
    fs::create_dir_all(&hidden_dir).unwrap();
    fs::write(hidden_dir.join("state.actions"), "[ ] Hidden task").unwrap();
    env.command()
        .arg("read")
        .arg("actions")
        .assert()
        .success()
        .stdout(predicate::str::contains("Visible task"))
        .stdout(predicate::str::contains("Hidden task").not());
}

const MALFORMED_ACTIONS: &str = "not valid actions syntax !!!\n[ ] Do not misattach me\n";

#[test]
fn test_read_acts_file_refuses_a_quarantined_target() {
    // Recovered field/UUID attachment is not trustworthy enough to enter
    // semantic output. The caller named this file, so its quarantine is the
    // command's own failure: exit non-zero with the reason and a next step.
    let env = TestEnv::new();
    env.write_text("charters/malformed.actions", MALFORMED_ACTIONS);
    let path = env.data_dir.join("charters").join("malformed.actions");
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--file")
        .arg(&path)
        .assert()
        .failure()
        .stderr(predicate::str::contains("cannot read malformed.actions"))
        .stderr(predicate::str::contains("parser issue(s); first at line 1"))
        .stderr(predicate::str::contains("clearhead lint file"))
        .stderr(predicate::str::contains("workspace violation").not())
        .stdout(predicate::str::contains("Do not misattach me").not());
}

#[test]
fn test_read_acts_charter_refuses_a_quarantined_target() {
    let env = TestEnv::new();
    env.write_text("charters/malformed.actions", MALFORMED_ACTIONS);
    env.write_text("charters/malformed.md", "# Malformed\n");
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--charter")
        .arg("malformed")
        .assert()
        .failure()
        .stderr(predicate::str::contains("cannot read malformed.actions"));
}

#[test]
fn test_read_acts_unscoped_shows_what_it_can_and_notes_the_violation() {
    let env = TestEnv::new();
    env.write_text("charters/malformed.actions", MALFORMED_ACTIONS);
    env.write_actions("inbox.actions", "[ ] Visible task");
    let output = env
        .command()
        .arg("read")
        .arg("actions")
        .assert()
        .success()
        .stdout(predicate::str::contains("Visible task"))
        .stdout(predicate::str::contains("Do not misattach me").not())
        .get_output()
        .clone();
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert_eq!(
        stderr.lines().collect::<Vec<_>>(),
        [format!(
            "warning: 1 workspace violation in {} (some data may be hidden); run `clearhead doctor` there",
            env.data_dir.display()
        )],
        "one notice line, nothing else"
    );
}

#[test]
fn test_read_actions_context_filter_exact_match() {
    let env = TestEnv::new();
    env.write_actions(
        "inbox.actions",
        "[ ] Write tests +work\n[ ] Buy milk +personal\n",
    );
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--context")
        .arg("work")
        .assert()
        .success()
        .stdout(predicate::str::contains("Write tests"))
        .stdout(predicate::str::contains("Buy milk").not());
}

#[test]
fn test_read_actions_context_filter_expands_hierarchy() {
    let env = TestEnv::new();
    // Config: computer → terminal → neovim
    env.write_config(r#"{"tag_hierarchies": {"computer": ["terminal"], "terminal": ["neovim"]}}"#);
    env.write_actions(
        "inbox.actions",
        "[ ] Edit config +neovim\n[ ] Browse web +browser\n[ ] Read a book +personal\n",
    );
    // Filtering by +computer should match +neovim (child of terminal, which is child of computer)
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--context")
        .arg("computer")
        .assert()
        .success()
        .stdout(predicate::str::contains("Edit config"))
        .stdout(predicate::str::contains("Browse web").not())
        .stdout(predicate::str::contains("Read a book").not());
}

#[test]
fn test_read_actions_context_filter_multiple_flags() {
    let env = TestEnv::new();
    env.write_actions(
        "inbox.actions",
        "[ ] Work task +work\n[ ] Personal task +personal\n[ ] Other task +other\n",
    );
    env.command()
        .arg("read")
        .arg("actions")
        .arg("--context")
        .arg("work")
        .arg("--context")
        .arg("personal")
        .assert()
        .success()
        .stdout(predicate::str::contains("Work task"))
        .stdout(predicate::str::contains("Personal task"))
        .stdout(predicate::str::contains("Other task").not());
}

#[test]
fn test_add_action_creates_a_missing_charter_anchor() {
    // A charter can exist as prose before it has an actions anchor — a fresh
    // charter, or one promoted out of `someday/`. `add action --charter`
    // derives the anchor the loader pairs with that document instead of
    // refusing, and delivery materializes it.
    let env = TestEnv::new();
    env.write_text(
        "charters/notes.md",
        "---\nid: 01a0b456-0000-7000-8000-000000000abc\nalias: notes\n---\n# Notes\n",
    );

    env.command()
        .args([
            "add",
            "action",
            "First captured action",
            "--charter",
            "notes",
        ])
        .assert()
        .success()
        .stdout(predicate::str::contains(r#""kind":"added""#));

    let content = fs::read_to_string(env.data_dir.join("charters").join("notes.actions")).unwrap();
    assert!(content.contains("First captured action"), "got: {content}");
}

#[test]
fn test_add_action_by_file_reminds_for_a_document_only_charter() {
    let env = TestEnv::new();
    let id = "01a0b456-0000-7000-8000-000000000abc";
    env.write_text(
        "charters/notes.md",
        &format!("---\nid: {id}\nalias: notes\n---\n# Notes with spaces; $(echo unsafe)\n"),
    );
    let reminder = format!("clearhead update charter urn:uuid:{id} --state active");

    // The anchor does not exist yet; the explicit absolute path must still
    // identify the document-only charter before delivery materializes it.
    env.command()
        .args(["add", "action", "First captured action", "--file"])
        .arg(env.data_dir.join("charters/notes.actions"))
        .assert()
        .success()
        .stderr(predicate::str::contains(reminder.clone()));

    // Once materialized, the same path still identifies the charter.
    env.command()
        .args(["add", "action", "Second captured action", "--file"])
        .arg(env.data_dir.join("charters/notes.actions"))
        .assert()
        .success()
        .stderr(predicate::str::contains(reminder));
}

#[test]
fn test_add_action_creates_the_primary_anchor_of_a_readme_charter() {
    // The primary pairing: `README.md` anchors its collection's
    // `next.actions`, not `README.actions`.
    let env = TestEnv::new();
    env.write_text(
        "charters/probe/README.md",
        "---\nid: 01a0b456-0000-7000-8000-000000000def\nalias: probe\n---\n# Probe\n",
    );

    env.command()
        .args(["add", "action", "Collection action", "--charter", "probe"])
        .assert()
        .success()
        .stdout(predicate::str::contains(r#""kind":"added""#));

    let content = fs::read_to_string(
        env.data_dir
            .join("charters")
            .join("probe")
            .join("next.actions"),
    )
    .unwrap();
    assert!(content.contains("Collection action"), "got: {content}");
}

const REF_TASK: &str = "[ ] Reference task #01951111-cfa6-718d-b303-d7107f4005b3";

#[test]
fn reference_arguments_take_the_sigil_and_urn_forms() {
    let env = TestEnv::new();
    env.write_actions("next.actions", REF_TASK);
    for reference in ["#01951111", "urn:uuid:01951111-cfa6-718d-b303-d7107f4005b3"] {
        env.command()
            .args(["show", "action", reference])
            .assert()
            .success()
            .stdout(predicate::str::contains("Reference task"));
    }
    env.command()
        .args(["show", "action", "urn:uuid:01951111"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("full UUID"));
}

#[test]
fn bare_uuid_prefix_argument_errors_with_the_quoted_sigil_hint() {
    let env = TestEnv::new();
    env.write_actions("next.actions", REF_TASK);
    env.command()
        .args(["show", "action", "01951111"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("'#01951111'"))
        .stderr(predicate::str::contains("shell comment"))
        .stderr(predicate::str::contains(
            "urn:uuid:01951111-cfa6-718d-b303-d7107f4005b3",
        ));
}

#[test]
fn plan_filter_requires_a_uuid_reference() {
    let env = TestEnv::new();
    env.write_actions("next.actions", REF_TASK);
    env.command()
        .args(["read", "actions", "--plan", "01951111"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("'#01951111'"));
}

/// Under the root charter `life`, two charters that each hold an action
/// aliased `task`, and a charter `sub` under `work`: only an alias path tells
/// the `task`s apart. A path starts at a root charter, as in `.actions` files.
fn alias_path_workspace() -> TestEnv {
    let env = TestEnv::new();
    env.write_text(
        "charters/README.md",
        "---\nid: 01a0b456-0000-7000-8000-000000000a00\nalias: life\n---\n# Life\n",
    );
    env.write_text(
        "charters/work/README.md",
        "---\nid: 01a0b456-0000-7000-8000-000000000a01\nalias: work\n---\n# Work\n",
    );
    env.write_text(
        "charters/work/next.actions",
        "[ ] Work task =task #01953333-0000-7000-8000-000000000003\n",
    );
    env.write_text(
        "charters/home/README.md",
        "---\nid: 01a0b456-0000-7000-8000-000000000a02\nalias: home\n---\n# Home\n",
    );
    env.write_text(
        "charters/home/next.actions",
        "[ ] Home task =task #01954444-0000-7000-8000-000000000004\n",
    );
    env.write_text(
        "charters/sub/README.md",
        "---\nid: 01a0b456-0000-7000-8000-000000000a03\nalias: sub\nparent: work\n---\n# Work subcharter\n",
    );
    env
}

#[test]
fn alias_path_arguments_resolve_through_the_charter_hierarchy() {
    let env = alias_path_workspace();
    for (reference, name, other) in [
        ("life/work/task", "Work task", "Home task"),
        ("/life/work/task", "Work task", "Home task"),
        ("life/home/task", "Home task", "Work task"),
        ("a:life/home/task", "Home task", "Work task"),
    ] {
        env.command()
            .args(["show", "action", reference])
            .assert()
            .success()
            .stdout(predicate::str::contains(name))
            .stdout(predicate::str::contains(other).not());
    }
    env.command()
        .args([
            "update",
            "action",
            "life/home/task",
            "--name",
            "Renamed",
            "--dry-run",
        ])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "01954444-0000-7000-8000-000000000004",
        ));
    env.command()
        .args(["show", "charter", "life/work/sub"])
        .assert()
        .success()
        .stdout(predicate::str::contains("Work subcharter"));
    env.command()
        .args([
            "complete",
            "action",
            "task",
            "--charter",
            "life/home",
            "--dry-run",
        ])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "01954444-0000-7000-8000-000000000004",
        ));
    env.command()
        .args(["show", "notes", "life/work/task"])
        .assert()
        .success()
        .stdout(predicate::str::contains(
            "01953333-0000-7000-8000-000000000003",
        ));
    // A bare alias shared across scopes stays ambiguous; the path is the cure.
    env.command()
        .args(["show", "action", "task"])
        .assert()
        .failure();
    // A path that does not start at a root, or whose segment names nothing,
    // is not found, never some other action.
    for reference in ["work/task", "life/work/missing"] {
        env.command()
            .args(["show", "action", reference])
            .assert()
            .failure();
    }
}
