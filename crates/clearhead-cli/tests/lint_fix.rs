mod common;

use common::TestEnv;

#[test]
fn lint_fix_rewrites_bare_uuid_references_in_a_workspace_file() {
    let env = TestEnv::new();
    env.write_actions(
        "other.actions",
        "[ ] Target #01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n\
         [ ] Twin one #0195aaaa-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n\
         [ ] Twin two #0195aaaa-bbbb-7bbb-bbbb-bbbbbbbbbbbb\n",
    );
    env.write_actions(
        "next.actions",
        "[ ] B #0195bbbb-0000-7000-8000-000000000001\n< 01951111\n\n\
         [ ] C #0195bbbb-0000-7000-8000-000000000002\n< #0195aaaa\n",
    );
    let path = env.data_dir.join("charters/next.actions");

    let lint = env
        .command()
        .args(["lint", "file"])
        .arg(&path)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&lint.stdout);
    assert!(stdout.contains("next.actions:2:3: WARN"), "{stdout}");
    assert!(
        stdout.contains("[W018]") && stdout.contains("[W011]"),
        "{stdout}"
    );

    let fix = env
        .command()
        .args(["lint", "file", "--fix"])
        .arg(&path)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&fix.stdout);
    assert!(fix.status.success(), "{stdout}");
    assert!(!stdout.contains("W018"), "{stdout}");
    // W011 is not fixable: it stays reported and its reference unchanged.
    assert!(stdout.contains("[W011]"), "{stdout}");
    assert_eq!(
        std::fs::read_to_string(&path).unwrap(),
        "[ ] B #0195bbbb-0000-7000-8000-000000000001\n< #01951111\n\n\
         [ ] C #0195bbbb-0000-7000-8000-000000000002\n< #0195aaaa\n"
    );
}

#[test]
fn lint_fix_needs_a_file_to_rewrite() {
    let env = TestEnv::new();
    let output = env
        .command()
        .args(["lint", "file", "--fix"])
        .write_stdin("[ ] B <x\n")
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("--fix"));
}
