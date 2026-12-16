#![allow(dead_code)]
use assert_cmd::Command;
use std::collections::{BTreeMap, HashMap};
use std::ffi::OsStr;
use std::fs;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// The declared id of each named charter tests use, so that it owns its
/// calendar collection, `plans/<id>/` (workspace.md, Plans).
pub fn charter_id(name: &str) -> &'static str {
    match name {
        "inbox" => "01951111-0000-7000-8000-0000000000c1",
        "work" => "01951111-0000-7000-8000-0000000000c2",
        "fresh" => "01951111-0000-7000-8000-0000000000c3",
        "review" => "01951111-0000-7000-8000-0000000000c4",
        "dogfood" => "01951111-0000-7000-8000-0000000000c5",
        "job" => "01951111-0000-7000-8000-0000000000c6",
        "feature" => "01951111-0000-7000-8000-0000000000c7",
        _ => panic!("no test id for charter '{name}'"),
    }
}

/// Write `charters/<name>.md` under `data_root`, declaring [`charter_id`].
pub fn declare_charter(data_root: &Path, name: &str) {
    let path = data_root.join("charters").join(format!("{name}.md"));
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(
        path,
        format!("---\nid: {}\n---\n# {name}\n", charter_id(name)),
    )
    .unwrap();
}

/// The calendar collection of the charter `name` under `data_root`.
pub fn collection(data_root: &Path, name: &str) -> PathBuf {
    data_root.join("plans").join(charter_id(name))
}

/// The root charter id [`TestEnv::declare_root`] writes; it names the root's
/// calendar collection.
pub const ROOT_ID: &str = "01951111-0000-7000-8000-0000000000f0";

/// Isolated environment with temp XDG directories for CLI integration tests.
pub struct TestEnv {
    pub _temp_dir: TempDir,
    pub config_dir: PathBuf,
    pub data_dir: PathBuf,
    pub state_dir: PathBuf,
    pub work_dir: PathBuf,
}

impl TestEnv {
    pub fn new() -> Self {
        let temp_dir = TempDir::new().expect("Failed to create temp dir");
        let config_dir = temp_dir.path().join("config/clearhead");
        let data_dir = temp_dir.path().join("data/clearhead");
        let state_dir = temp_dir.path().join("state/clearhead");
        let work_dir = temp_dir.path().join("work");

        fs::create_dir_all(&config_dir).expect("Failed to create config dir");
        fs::create_dir_all(&data_dir).expect("Failed to create data dir");
        fs::create_dir_all(&state_dir).expect("Failed to create state dir");
        fs::create_dir_all(&work_dir).expect("Failed to create work dir");

        TestEnv {
            _temp_dir: temp_dir,
            config_dir,
            data_dir,
            state_dir,
            work_dir,
        }
    }

    pub fn write_config(&self, content: &str) {
        let config_path = self.config_dir.join("config.json");
        fs::write(config_path, content).expect("Failed to write config");
    }

    /// Write workspace identity config for tests that need a stable workspace node.
    pub fn with_workspace_identity(&self) -> &Self {
        self.write_config(r#"{"workspace_id":"test-workspace","workspace_name":"test"}"#);
        self
    }

    /// Declare the root charter's id in `charters/README.md`, so the root owns
    /// its calendar collection, `plans/<ROOT_ID>/` (workspace.md, Plans).
    pub fn declare_root(&self) -> &Self {
        self.write_text(
            "charters/README.md",
            &format!("---\nid: {ROOT_ID}\n---\n# Root\n"),
        );
        self
    }

    /// The root charter's calendar collection, once [`declare_root`](Self::declare_root).
    pub fn root_plans(&self) -> PathBuf {
        self.data_dir.join("plans").join(ROOT_ID)
    }

    /// [`declare_charter`] in this workspace.
    pub fn declare(&self, name: &str) -> &Self {
        declare_charter(&self.data_dir, name);
        self
    }

    /// [`collection`] in this workspace.
    pub fn plans(&self, name: &str) -> PathBuf {
        collection(&self.data_dir, name)
    }

    pub fn write_actions(&self, filename: &str, content: &str) {
        let path = self.data_dir.join("charters").join(filename);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("Failed to create actions parent dir");
        }
        fs::write(path, content).expect("Failed to write actions file");
    }

    pub fn write_plan_ics(&self, charter_slug: &str, filename: &str, summaries: &[&str]) {
        let content = Self::ics_content(summaries);
        let path = self
            .data_dir
            .join("plans")
            .join(charter_slug)
            .join(filename);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("Failed to create plan ics parent dir");
        }
        fs::write(path, content).expect("Failed to write plan ics file");
    }

    pub fn write_text(&self, relative_path: &str, content: &str) {
        let path = self.data_dir.join(relative_path);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("Failed to create parent dirs");
        }
        fs::write(path, content).expect("Failed to write file");
    }

    pub fn ics_content(summaries: &[&str]) -> String {
        let mut content =
            "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//Test//EN\r\n".to_string();
        for (i, summary) in summaries.iter().enumerate() {
            content.push_str(&format!(
                "BEGIN:VTODO\r\nUID:test-uid-{}@test\r\nSUMMARY:{}\r\nDTSTART:20260428T100000Z\r\nRRULE:FREQ=WEEKLY\r\nEND:VTODO\r\n",
                i, summary
            ));
        }
        content.push_str("END:VCALENDAR\r\n");
        content
    }

    pub fn command(&self) -> Command {
        Command::from_std(self.std_command())
    }

    pub fn std_command(&self) -> std::process::Command {
        self.command_with_binary(assert_cmd::cargo::cargo_bin!("clearhead"))
    }

    pub fn command_with_binary(&self, bin: impl AsRef<OsStr>) -> std::process::Command {
        let mut cmd = std::process::Command::new(bin);
        cmd.env("XDG_CONFIG_HOME", self.config_dir.parent().unwrap());
        cmd.env("XDG_DATA_HOME", self.data_dir.parent().unwrap());
        cmd.env("XDG_STATE_HOME", &self.state_dir);
        cmd.current_dir(&self.work_dir);
        cmd
    }
}

pub type WorkspaceTree = BTreeMap<PathBuf, Option<Vec<u8>>>;

/// Record directories and exact file bytes, with paths relative to the root.
pub fn snapshot_tree(root: &Path) -> WorkspaceTree {
    fn visit(root: &Path, path: &Path, snapshot: &mut WorkspaceTree) {
        if !path.exists() {
            return;
        }
        let relative = path.strip_prefix(root).unwrap().to_path_buf();
        if path.is_dir() {
            snapshot.insert(relative, None);
            for child in fs::read_dir(path).unwrap() {
                visit(root, &child.unwrap().path(), snapshot);
            }
        } else {
            snapshot.insert(relative, Some(fs::read(path).unwrap()));
        }
    }

    let mut snapshot = BTreeMap::new();
    visit(root, root, &mut snapshot);
    snapshot
}

pub fn specification_examples_dir() -> PathBuf {
    std::env::var("CLEARHEAD_SPEC_DIR")
        .map(PathBuf::from)
        .unwrap_or_else(|_| {
            PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../../specifications")
        })
        .join("examples/actions")
}

/// Read one canonical DSL example from the inert specifications checkout.
pub fn read_example(filename: &str) -> String {
    let example_path = specification_examples_dir().join(filename);
    fs::read_to_string(&example_path).unwrap_or_else(|_| {
        panic!(
            "Failed to read specification example {}: set CLEARHEAD_SPEC_DIR to a checkout \
                 of the specification release clearhead_core declares",
            example_path.display()
        )
    })
}

pub fn get_examples() -> HashMap<String, String> {
    let mut examples = HashMap::new();
    let examples_dir = specification_examples_dir();

    // Read all files in the examples directory
    let entries = fs::read_dir(&examples_dir).expect("Failed to read examples directory");

    for entry in entries {
        let entry = entry.expect("Failed to read directory entry");
        let path = entry.path();

        // Only process .actions files
        if !path.is_file() || path.extension().and_then(|e| e.to_str()) != Some("actions") {
            continue;
        }

        let example_name = path
            .file_stem()
            .and_then(|n| n.to_str())
            .expect("Invalid filename");

        // Read the file content
        let content = fs::read_to_string(&path)
            .unwrap_or_else(|_| panic!("Failed to read example file: {}", example_name));

        examples.insert(example_name.to_string(), content);
    }
    examples
}
