use assert_cmd::Command;
use predicates::prelude::*;
use std::fs;

/// Helper to get the binary path using the non-deprecated macro
fn get_cmd() -> Command {
    Command::new(assert_cmd::cargo::cargo_bin!("clearhead"))
}

#[test]
fn test_lint_cli_info_diagnostics() -> Result<(), Box<dyn std::error::Error>> {
    // Test with info-level diagnostic: completed action missing completion date (I001)
    let file_content =
        "[x] Completed action with no completion date #01942d99-4c27-77f6-9316-107024843939";
    let file_path = "test_lint_info.actions";

    fs::write(file_path, file_content)?;

    let mut cmd = get_cmd();

    cmd.arg("lint").arg("file").arg(file_path);

    cmd.assert()
        .success()
        .stdout(predicate::str::contains("I001"))
        .stdout(predicate::str::contains("INFO"));

    fs::remove_file(file_path)?;

    Ok(())
}

#[test]
fn test_lint_cli_success() -> Result<(), Box<dyn std::error::Error>> {
    let file_content = "[ ] Valid Action ^2025-01-01T12:00 #01942d99-4c27-77f6-9316-107024843939";
    let file_path = "test_lint_success.actions";

    fs::write(file_path, file_content)?;

    let mut cmd = get_cmd();

    cmd.arg("lint").arg("file").arg(file_path);

    cmd.assert()
        .success()
        .stdout(predicate::str::contains("no issues found"));

    fs::remove_file(file_path)?;

    Ok(())
}

const TARGETS: &str = "[ ] A #01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n[ ] A2 #01951111-bbbb-7bbb-bbbb-bbbbbbbbbbbb\n\n";

#[test]
fn reference_warnings_alone_do_not_fail_the_lint() {
    let dir = tempfile::tempdir().unwrap();
    for (reference, code) in [
        ("01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa", "W018"),
        ("#01951111", "W011"),
    ] {
        get_cmd()
            .current_dir(dir.path())
            .args(["lint", "file"])
            .write_stdin(format!("{TARGETS}[ ] B <{reference}\n"))
            .assert()
            .success()
            .stdout(predicate::str::contains("WARN").and(predicate::str::contains(code)))
            .stdout(predicate::str::contains("ERROR").not());
    }
}
