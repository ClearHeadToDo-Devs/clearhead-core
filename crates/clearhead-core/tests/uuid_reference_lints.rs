use clearhead_core::parse_document;
use clearhead_core::workspace::actions::LintDiagnostic;
use clearhead_core::workspace::predecessors::{PredecessorScope, fix_bare_uuid_references};

fn lint(source: &str) -> Vec<LintDiagnostic> {
    let doc = parse_document(source).unwrap();
    assert!(doc.syntax_errors.is_empty(), "{source}");
    PredecessorScope::default().lint_document(&doc)
}

fn codes(source: &str) -> Vec<String> {
    lint(source).into_iter().map(|d| d.code).collect()
}

fn fix(source: &str) -> String {
    fix_bare_uuid_references(source, &lint(source))
}

const A: &str = "[ ] A\n#01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n";

#[test]
fn a_bare_reference_matching_an_alias_is_never_reported() {
    let source = "[ ] A =01951111\n#01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n[ ] B\n< 01951111\n";
    assert!(codes(source).is_empty());
}

#[test]
fn a_bare_full_uuid_is_reported_and_rewritten_keeping_its_case() {
    let source = format!("{A}[ ] B\n< 01951111-AAAA-7aaa-aaaa-aaaaaaaaaaaa\n");
    assert_eq!(codes(&source), ["W018"]);
    let fixed = fix(&source);
    assert!(fixed.ends_with("< #01951111-AAAA-7aaa-aaaa-aaaaaaaaaaaa\n"));
    assert!(codes(&fixed).is_empty());
}

#[test]
fn a_bare_reference_matching_two_uuids_or_none_is_not_w018() {
    let two = format!("{A}[ ] A2\n#01951111-bbbb-7bbb-bbbb-bbbbbbbbbbbb\n\n[ ] B\n< 01951111\n");
    assert!(codes(&two).is_empty());
    assert!(codes(&format!("{A}[ ] B\n< 0195ffff\n")).is_empty());
}

#[test]
fn ambiguity_is_found_at_any_prefix_length_from_four() {
    let two = "[ ] A\n#01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n[ ] A2\n#01951111-bbbb-7bbb-bbbb-bbbbbbbbbbbb\n\n";
    for prefix in ["0195", "01951", "01951111", "01951111a"] {
        let expected: &[&str] = if prefix.ends_with('a') {
            &[]
        } else {
            &["W011"]
        };
        assert_eq!(
            codes(&format!("{two}[ ] B\n< #{prefix}\n")),
            expected,
            "{prefix}"
        );
    }
}

#[test]
fn a_bare_reference_matching_several_aliases_is_never_w018() {
    let source = format!(
        "{A}[ ] X1 =01951111\n#0195aaaa-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n[ ] X2 =01951111\n#0195bbbb-bbbb-7bbb-bbbb-bbbbbbbbbbbb\n\n[ ] B\n< 01951111\n"
    );
    assert!(codes(&source).is_empty());
}

#[test]
fn a_bare_reference_naming_exactly_one_charter_is_w018() {
    use clearhead_core::domain::Charter;
    use clearhead_core::workspace::charter::MarkdownCharter;

    let scope = PredecessorScope::new(&[MarkdownCharter::from(Charter {
        id: "01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa".parse().unwrap(),
        title: "Target".into(),
        ..Default::default()
    })]);
    let doc = parse_document("[ ] B <01951111\n").unwrap();
    let found: Vec<_> = scope
        .lint_document(&doc)
        .into_iter()
        .map(|d| d.code)
        .collect();
    assert_eq!(found, ["W018"]);
}

#[test]
fn w018_and_w011_point_at_the_reference_itself() {
    let bare = lint(&format!("{A}[ ] B <x  < 01951111\n"));
    assert_eq!(bare.len(), 1, "{bare:?}");
    let range = bare[0].range;
    assert_eq!((range.start_row, range.start_col), (3, 12));
    assert_eq!((range.end_row, range.end_col), (3, 20));

    let two = "[ ] A\n#01951111-aaaa-7aaa-aaaa-aaaaaaaaaaaa\n\n[ ] A2\n#01951111-bbbb-7bbb-bbbb-bbbbbbbbbbbb\n\n";
    let ambiguous = lint(&format!("{two}[ ] B\n< #0195\n"));
    assert_eq!(ambiguous.len(), 1, "{ambiguous:?}");
    let range = ambiguous[0].range;
    assert_eq!((range.start_row, range.start_col), (7, 2));
}

#[test]
fn the_fix_writes_each_reference_at_its_own_offset() {
    let source = format!("{A}[ ] B <01951111 +é<01951111\n");
    assert_eq!(codes(&source), ["W018", "W018"]);
    let fixed = fix(&source);
    assert!(
        fixed.ends_with("[ ] B <#01951111 +é<#01951111\n"),
        "{fixed}"
    );
    assert!(codes(&fixed).is_empty());

    let many = format!("{A}[ ] B{}\n", " <01951111".repeat(14));
    let fixed = fix(&many);
    assert!(
        fixed.ends_with(&format!("[ ] B{}\n", " <#01951111".repeat(14))),
        "{fixed}"
    );
    assert!(codes(&fixed).is_empty());
}

#[test]
fn the_fix_reaches_a_reference_on_the_line_after_its_marker() {
    let source = format!("{A}[ ] B <\n01951111\n");
    assert_eq!(codes(&source), ["W018"]);
    let fixed = fix(&source);
    assert!(fixed.ends_with("[ ] B <\n#01951111\n"), "{fixed}");
    assert!(codes(&fixed).is_empty());
}
