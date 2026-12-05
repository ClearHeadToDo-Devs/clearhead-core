use clearhead_core::parse_document;
use clearhead_core::workspace::predecessors::PredecessorScope;

fn codes(source: &str) -> Vec<String> {
    let doc = parse_document(source).unwrap();
    PredecessorScope::default()
        .lint_document(&doc)
        .into_iter()
        .map(|d| d.code)
        .collect()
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
    let doc = parse_document(&source).unwrap();
    let fixed = PredecessorScope::default().fix_bare_uuid_references(&source, &doc);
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
