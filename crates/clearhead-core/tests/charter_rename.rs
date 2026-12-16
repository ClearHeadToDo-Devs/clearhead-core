//! `clearhead rename charter`, Core half: which bytes change when a charter
//! takes a new alias (=rename-charter). Moving its files and calendar
//! collection belongs to the CLI's filesystem module; see its tests.
use clearhead_core::workspace::{
    CharterRenameError, MountInventory, MountReadEvidence, ResourceRevision, ResourceSnapshot,
    WorkspaceAssemblyInput, WorkspaceInventory, WorkspaceMounts, WorkspacePath, WorkspaceSnapshot,
    plan_charter_rename,
};
use std::collections::BTreeMap;
use uuid::Uuid;

fn id(n: u128) -> Uuid {
    Uuid::from_u128(0x01a27e10_0000_7000_8000_000000000000 + n)
}

fn charter(n: u128, alias: &str, extra: &str) -> String {
    format!(
        "---\nid: {}\nalias: {alias}\n{extra}---\n# Charter {n}\n",
        id(n)
    )
}

const ROOT: u128 = 1;
const WORK: u128 = 2;

/// A root `home`, a directory-form `work` holding `ship`, a subcharter of
/// `work` in directory form and one by `parent:`, and `other`.
fn base() -> Vec<(String, String)> {
    [
        ("charters/README.md", charter(ROOT, "home", "")),
        (
            "charters/next.actions",
            format!("[ ] Root task\n#{}\n", id(101)),
        ),
        ("charters/work/README.md", charter(WORK, "work", "")),
        (
            "charters/work/next.actions",
            format!("[ ] Ship =ship\n#{}\n", id(102)),
        ),
        ("charters/work/feature.md", charter(3, "feature", "")),
        ("charters/other.md", charter(4, "other", "")),
        ("charters/side.md", charter(5, "side", "parent: work\n")),
    ]
    .into_iter()
    .map(|(path, text)| (path.to_owned(), text))
    .collect()
}

fn with(mut files: Vec<(String, String)>, extra: &[(&str, String)]) -> Vec<(String, String)> {
    files.extend(
        extra
            .iter()
            .map(|(path, text)| ((*path).to_owned(), text.clone())),
    );
    files
}

fn input(files: &[(String, String)]) -> WorkspaceAssemblyInput {
    let path = |p: &str| WorkspacePath::new(p).unwrap();
    let revision = |p: &str| ResourceRevision::new(p);
    WorkspaceAssemblyInput {
        root_charter: "home".into(),
        inventory: WorkspaceMounts {
            workspace: MountInventory {
                files: WorkspaceInventory::new(files.iter().map(|(p, _)| (path(p), revision(p)))),
                collections: Default::default(),
            },
            external_plans: None,
        },
        reads: WorkspaceMounts {
            workspace: MountReadEvidence {
                snapshot: WorkspaceSnapshot::new(files.iter().map(|(p, text)| {
                    ResourceSnapshot::new(path(p), text.as_bytes().to_vec(), revision(p))
                }))
                .unwrap(),
                failures: vec![],
            },
            external_plans: None,
        },
        charter_ids: Default::default(),
        now: "2026-12-16T00:00:00Z".parse().unwrap(),
    }
}

/// The rename's rewrites as path → new text, so a test states every file
/// that changes and, by omission, every file that does not.
fn rewrites(files: &[(String, String)], charter: u128, alias: &str) -> BTreeMap<String, String> {
    plan_charter_rename(&input(files), id(charter), alias)
        .unwrap()
        .rewrites
        .into_iter()
        .map(|(path, text)| (path.as_str().to_owned(), text))
        .collect()
}

fn expected(pairs: &[(&str, String)]) -> BTreeMap<String, String> {
    pairs
        .iter()
        .map(|(p, t)| ((*p).to_owned(), t.clone()))
        .collect()
}

#[test]
fn references_to_the_charter_are_rewritten_in_live_completed_and_archived_files() {
    let refs = |alias: &str, n: u128, state: &str| {
        format!(
            "[{state}] Linked *{alias}\n#{}\n< home/{alias}/ship\n< a:home/{alias}/ship\n",
            id(n)
        )
    };
    let files = with(
        base(),
        &[
            ("charters/other.actions", refs("work", 104, " ")),
            ("charters/other.completed.actions", refs("work", 105, "x")),
            (
                "archive/01a27e10-0000-7000-8000-0000000000aa.actions",
                refs("work", 106, "x"),
            ),
        ],
    );
    assert_eq!(
        rewrites(&files, WORK, "job"),
        expected(&[
            (
                "archive/01a27e10-0000-7000-8000-0000000000aa.actions",
                refs("job", 106, "x")
            ),
            ("charters/other.actions", refs("job", 104, " ")),
            ("charters/other.completed.actions", refs("job", 105, "x")),
            ("charters/side.md", charter(5, "side", "parent: job\n")),
            ("charters/work/README.md", charter(WORK, "job", "")),
        ])
    );
}

#[test]
fn a_habit_line_naming_the_charter_is_renamed_like_any_line() {
    // Rename reads every file as syntax; a Habit is never lowered to an Action.
    let habit = |alias: &str| {
        format!(
            "[ ] Weekly review *{alias} @2026-12-14T09:00/2026-12-14T10:00 R:FREQ=WEEKLY\n#{}\n< home/{alias}/ship\n",
            id(120)
        )
    };
    let files = with(base(), &[("charters/other.habits.actions", habit("work"))]);
    let changed = rewrites(&files, WORK, "job");
    assert_eq!(
        changed.get("charters/other.habits.actions"),
        Some(&habit("job"))
    );
}

#[test]
fn a_path_is_rewritten_when_its_prefix_names_the_charter_even_if_the_rest_is_gone() {
    // A completed or archived predecessor may name an Action that no longer
    // loads; the segment naming the charter still changes.
    let gone = |alias: &str| format!("[x] Old\n#{}\n< home/{alias}/archived-step\n", id(106));
    let files = with(
        base(),
        &[("charters/other.completed.actions", gone("work"))],
    );
    let changed = rewrites(&files, WORK, "job");
    assert_eq!(
        changed.get("charters/other.completed.actions"),
        Some(&gone("job"))
    );
}

#[test]
fn only_references_that_resolve_to_this_charter_change() {
    let text = format!(
        "[ ] An action aliased work =work\n#{a}\n\n\
         [ ] Unrooted path, which resolves to nothing\n#{b}\n< work/ship\n\n\
         [ ] By id\n#{c}\n< #{ship}\n\n\
         [ ] In prose $ see home/work/ship and *work $\n#{d}\n\n\
         [ ] Through other's own action\n#{e}\n< home/other/work\n",
        a = id(110),
        b = id(111),
        c = id(112),
        d = id(113),
        e = id(114),
        ship = id(102),
    );
    let by_id = charter(6, "gone", &format!("parent: {}\n", id(WORK)));
    let files = with(
        base(),
        &[
            ("charters/other.actions", text),
            ("archive/01a27e10-0000-7000-8000-000000000006.md", by_id),
        ],
    );
    assert_eq!(
        rewrites(&files, WORK, "job"),
        expected(&[
            ("charters/side.md", charter(5, "side", "parent: job\n")),
            ("charters/work/README.md", charter(WORK, "job", "")),
        ])
    );
}

#[test]
fn a_charter_named_by_its_file_gets_no_alias_field() {
    // Its file name is its alias; moving the file renames it.
    let unnamed = format!("---\nid: {}\n---\n# Charter 7\n", id(7));
    let files = with(base(), &[("charters/plain.md", unnamed)]);
    assert_eq!(rewrites(&files, 7, "simple"), expected(&[]));
}

#[test]
fn renaming_the_root_rewrites_its_alias_and_every_rooted_path() {
    let path = |root: &str| format!("[ ] Next\n#{}\n< {root}/work/ship\n", id(104));
    let files = with(base(), &[("charters/other.actions", path("home"))]);
    assert_eq!(
        rewrites(&files, ROOT, "base"),
        expected(&[
            ("charters/README.md", charter(ROOT, "base", "")),
            ("charters/other.actions", path("base")),
        ])
    );
}

#[test]
fn an_alias_another_charter_holds_is_refused_whatever_its_case() {
    for taken in ["feature", "Other", "HOME"] {
        assert!(
            matches!(
                plan_charter_rename(&input(&base()), id(WORK), taken),
                Err(CharterRenameError::AliasTaken { .. })
            ),
            "{taken}"
        );
    }
}

#[test]
fn an_alias_the_grammar_cannot_write_is_refused() {
    // An alias is what `=alias` and `*alias` can write: [A-Za-z0-9_-]+.
    for invalid in ["", "two words", "a/b", "#0195", "c:job", "jöb"] {
        assert!(
            matches!(
                plan_charter_rename(&input(&base()), id(WORK), invalid),
                Err(CharterRenameError::InvalidAlias { .. })
            ),
            "{invalid:?}"
        );
    }
}

#[test]
fn an_unknown_charter_is_refused() {
    assert!(matches!(
        plan_charter_rename(&input(&base()), id(99), "job"),
        Err(CharterRenameError::UnknownCharter(_))
    ));
}
