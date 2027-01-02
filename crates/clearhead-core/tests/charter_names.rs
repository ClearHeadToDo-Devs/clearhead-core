//! specifications/workspace.md, "Charter names from paths".

use std::path::Path;

use clearhead_core::workspace::charter_stem;

#[test]
fn a_file_belongs_to_the_charter_its_path_names() {
    for (stem, paths) in [
        (
            "health",
            &[
                "health.md",
                "health.actions",
                "health.habits.actions",
                "health.completed.actions",
            ][..],
        ),
        (
            "work",
            &[
                "work/README.md",
                "work/next.actions",
                "work/next.habits.actions",
                "work/work.completed.actions",
                "/repo/.clearhead/charters/work/README.md",
            ],
        ),
        ("obs", &["work/obs.md", "work/obs.actions"]),
    ] {
        for path in paths {
            assert_eq!(charter_stem(Path::new(path)), stem, "{path}");
        }
    }
}

#[test]
fn root_files_keep_the_reserved_next_stem() {
    for file in [
        "README.md",
        "next.actions",
        "next.habits.actions",
        "next.completed.actions",
    ] {
        for dir in ["", "charters", "/repo/.clearhead/charters"] {
            let path = Path::new(dir).join(file);
            assert_eq!(charter_stem(&path), "next", "{}", path.display());
        }
    }
}
