//! Every implementation of the charter-stem derivation (this crate, the CLI, the
//! nvim plugin) is tested against `fixtures/charter-stem/cases.tsv`.

use std::path::Path;

#[test]
fn charter_stem_matches_the_shared_fixture() {
    let cases = include_str!("fixtures/charter-stem/cases.tsv");
    let mut checked = 0;
    for line in cases
        .lines()
        .filter(|l| !l.is_empty() && !l.starts_with('#'))
    {
        let (path, stem) = line.split_once('\t').expect("path<TAB>stem");
        assert_eq!(
            clearhead_core::workspace::charter_stem(Path::new(path)),
            stem,
            "{path}"
        );
        checked += 1;
    }
    assert!(checked > 10);
}
