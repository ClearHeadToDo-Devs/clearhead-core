#[cfg(test)]
mod cases {
    use super::super::*;
    use crate::workspace::actions::source::TreeWrapper;

    fn parse_actions(source: &str) -> ActionList {
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&tree_sitter_actions::LANGUAGE.into())
            .expect("Failed to set language");

        let tree = parser.parse(source, None).expect("Failed to parse");
        let tree_wrapper = TreeWrapper {
            tree,
            source: source.to_string(),
        };

        tree_wrapper
            .try_into()
            .expect("Failed to convert to ActionList")
    }

    /// Replaces e726274's temporary refusal: retain the rule for every writer.
    #[test]
    fn recurrence_is_retained_not_dropped() {
        let source = "[ ] Walk @2026-11-05T07:00 R:FREQ=DAILY\n  >[ ] Shoes\n";
        let tree = parse_tree(source).unwrap();
        let parsed: crate::workspace::actions::source::ParsedDocument = TreeWrapper {
            tree,
            source: source.to_string(),
        }
        .try_into()
        .unwrap();
        assert_eq!(parsed.actions.len(), 2);
        assert!(parsed.syntax_errors.is_empty());
        assert_eq!(
            parsed.actions[0].recurrence_rule.as_deref(),
            Some("FREQ=DAILY")
        );
    }

    #[test]
    fn test_parse_simple_action() {
        let source = "[ ] Buy milk";
        let actions = parse_actions(source);

        assert_eq!(actions.len(), 1);
        assert_eq!(actions[0].name, "Buy milk");
        assert_eq!(actions[0].state, ActionState::NotStarted);
        assert_eq!(actions[0].parent_id, None);
    }

    #[test]
    fn test_parse_with_metadata() {
        let source = "[x] Buy groceries $from the store$ !1 +shopping";
        let actions = parse_actions(source);

        assert_eq!(actions.len(), 1);
        assert_eq!(actions[0].name, "Buy groceries");
        assert_eq!(actions[0].state, ActionState::Completed);
        assert_eq!(
            actions[0].description.as_ref().map(|s| s.trim()),
            Some("from the store")
        );
        assert_eq!(actions[0].priority, Some(1));
        assert!(actions[0].contexts.is_some());
    }

    #[test]
    fn test_parse_with_children() {
        let source = "[ ] Parent action\n> [ ] Child action\n>> [ ] Grandchild action";
        let actions = parse_actions(source);

        assert_eq!(actions.len(), 3);

        // Check parent
        assert_eq!(actions[0].name, "Parent action");
        assert_eq!(actions[0].parent_id, None);

        // Check child
        assert_eq!(actions[1].name, "Child action");
        assert_eq!(actions[1].parent_id, Some(actions[0].id));

        // Check grandchild
        assert_eq!(actions[2].name, "Grandchild action");
        assert_eq!(actions[2].parent_id, Some(actions[1].id));
    }

    #[test]
    fn test_parse_with_predecessors_uuid() {
        let pred_uuid = "01951111-cfa6-718d-b303-d7107f4005b3";
        let source = format!("[ ] Task B < #{}", pred_uuid);
        let actions = parse_actions(&source);

        assert_eq!(actions.len(), 1);
        assert_eq!(actions[0].name, "Task B");
        assert!(actions[0].predecessors.is_some());
        let preds = actions[0].predecessors.as_ref().unwrap();
        assert_eq!(preds.len(), 1);
        assert_eq!(preds[0].raw_ref, format!("#{pred_uuid}"));
        assert_eq!(preds[0].resolved_uuid.unwrap().to_string(), pred_uuid);
    }

    #[test]
    fn test_parse_with_multiple_predecessors() {
        let uuid1 = "01951111-cfa6-718d-b303-d7107f4005b3";
        let uuid2 = "02961111-cfa6-718d-b303-d7107f4005b3";
        let source = format!("[ ] Deploy < #{} < #{}", uuid1, uuid2);
        let actions = parse_actions(&source);

        assert_eq!(actions.len(), 1);
        assert!(actions[0].predecessors.is_some());
        let preds = actions[0].predecessors.as_ref().unwrap();
        assert_eq!(preds.len(), 2);
    }

    #[test]
    fn bare_uuid_predecessor_is_an_alias_not_an_identity() {
        let source = "[ ] Wait <deadbeef-0000-0000-0000-000000000005";
        let actions = parse_actions(source);
        let predecessor = &actions[0].predecessors.as_ref().unwrap()[0];
        assert_eq!(predecessor.raw_ref, "deadbeef-0000-0000-0000-000000000005");
        assert_eq!(predecessor.resolved_uuid, None);
    }

    #[test]
    fn uuid_predecessors_preserve_sigil_on_format_round_trip() {
        for reference in [
            "#deadbeef",
            "#DEADBEEF0000",
            "#deadbeef-0000-0000-0000-000000000005",
        ] {
            let source = format!("[ ] Wait <{reference}");
            let actions = parse_actions(&source);
            let predecessor = &actions[0].predecessors.as_ref().unwrap()[0];
            assert_eq!(predecessor.raw_ref, reference);
            let text = actions[0].to_string();
            assert!(text.contains(&format!("<{reference}")), "{text}");
            let reparsed = parse_actions(&text);
            assert_eq!(reparsed[0].predecessors, actions[0].predecessors);
        }
    }

    #[test]
    fn test_parse_with_predecessor_name() {
        let source = "[ ] Task B < Task A";
        let actions = parse_actions(source);

        assert_eq!(actions.len(), 1);
        assert_eq!(actions[0].name, "Task B");
        assert!(actions[0].predecessors.is_some());
        let preds = actions[0].predecessors.as_ref().unwrap();
        assert_eq!(preds.len(), 1);
        assert_eq!(preds[0].raw_ref, "Task A");
        assert_eq!(preds[0].resolved_uuid, None); // Name doesn't resolve to UUID yet

        // Verify round-trip formatting preserves the name
        let formatted = format!("{}", actions[0]);
        assert!(formatted.contains("<Task A"));
    }

    #[test]
    fn test_format_with_predecessors() {
        let pred_uuid = Uuid::parse_str("01951111-cfa6-718d-b303-d7107f4005b3").unwrap();
        let pred_ref = PredecessorRef {
            raw_ref: format!("#{pred_uuid}"),
            resolved_uuid: Some(pred_uuid),
        };
        let action = Action {
            id: Uuid::new_v4(),
            parent_id: None,
            state: ActionState::NotStarted,
            name: "Task B".to_string(),
            predecessors: Some(vec![pred_ref]),
            ..Default::default()
        };

        let formatted = format!("{}", action);
        assert!(formatted.contains(&pred_uuid.to_string()));
        assert!(formatted.contains("<"));
    }

    #[test]
    fn a_typed_predecessor_is_written_without_escapes() {
        let written = |raw_ref: &str| {
            let action = Action {
                name: "Host".to_string(),
                predecessors: Some(vec![PredecessorRef {
                    raw_ref: raw_ref.to_string(),
                    resolved_uuid: None,
                }]),
                ..Default::default()
            };
            format!("{action}")
        };
        assert!(written("c:home/groceries").contains(" <c:home/groceries"));
        assert!(written("a:shop").contains(" <a:shop"));
        // A digit after the colon is not a typed reference, so the colon stays
        // escaped rather than reading back as a due date.
        assert!(written("a:2026").contains(r" <a\:2026"));
    }

    #[test]
    fn test_parse_space_separated_contexts_preserves_all_tags() {
        // Regression for the multi-tag data-loss bug (cli charter 019f268f-eb4e):
        // the spec documents space-separated tags (action_file_format.md line 145,
        // `+work +meeting +client`), which parse as separate context nodes. The
        // parser must collect every node, not silently keep only the last —
        // silent loss on a source-of-truth file is the trust-destroying event.
        let source = "[ ] Prepare deck +work +meeting +client";
        let actions = parse_actions(source);

        assert_eq!(actions.len(), 1);
        let contexts = actions[0]
            .contexts
            .as_ref()
            .expect("space-separated tags should parse to Some");
        assert_eq!(
            contexts,
            &vec![
                "work".to_string(),
                "meeting".to_string(),
                "client".to_string()
            ],
            "every space-separated tag must survive parsing, not just the last"
        );
    }

    #[test]
    fn test_parse_empty_context_behavior() {
        // This test confirms that the new permissive grammar/parser treats a standalone "+"
        // as a valid context node with an empty tag string.
        let source = "[ ] Task +";
        let actions = parse_actions(source);
        assert_eq!(actions.len(), 1);

        // The permissive grammar accepts "+", resulting in Some([""])
        assert!(actions[0].contexts.is_some());
        let contexts = actions[0].contexts.as_ref().unwrap();
        assert_eq!(contexts.len(), 1);
        assert_eq!(contexts[0], "");
    }

    #[test]
    fn test_escape_unescape_are_inverse() {
        // escape_name -> unescape_name must be the identity for names carrying
        // reserved sigils, a literal backslash, and a link (left untouched).
        for name in [
            "save $500 for the trip",
            "review PR #42 before <friday",
            "ratio 3:1 and 50% off *now*",
            r"path C:\temp\logs",
            "see [[docs|http://example.com/a?x=1]] and $5",
            "plain title, no sigils",
            "calendar task [CalDAV verified]",
        ] {
            assert_eq!(
                unescape_field(&escape_name(name)),
                name,
                "escape/unescape not inverse for {name:?}"
            );
        }
    }

    #[test]
    fn test_escape_name_leaves_links_intact() {
        let name = "see [[docs|http://example.com/a?x=1]] and $5";
        let escaped = escape_name(name);
        assert!(
            escaped.contains("[[docs|http://example.com/a?x=1]]"),
            "link internals must not be escaped: {escaped:?}"
        );
        assert!(
            escaped.contains(r"\$5"),
            "a sigil outside the link must still be escaped: {escaped:?}"
        );
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn test_reserved_chars_in_name_survive_full_format_pipeline() {
        // The Decision-33 residue: a name with reserved sigils must survive the
        // real formatter -> Topiary -> parser trip, not just the raw Display.
        use crate::workspace::actions::format::{OutputFormat, format};
        for raw in [
            "save $500 for the trip",
            "review PR #42 before <friday",
            "ratio 3:1 and 50% off",
            r"path C:\temp\logs",
            "calendar task [CalDAV verified]",
        ] {
            let action = Action::new(raw);
            let text = format(&vec![action.clone()], OutputFormat::Actions, None, None)
                .expect("format should succeed");
            let parsed = parse_actions(&text);
            assert_eq!(parsed.len(), 1, "one action for {raw:?}; text was {text:?}");
            assert_eq!(
                parsed[0].name, raw,
                "name did not survive the format->Topiary->parse trip; text was {text:?}"
            );
        }
    }

    #[cfg(feature = "formatting")]
    #[test]
    fn multiline_description_round_trips_verbatim() {
        let source = "[ ] Record outcome $first paragraph.\n\nsecond paragraph.$";
        let parsed = parse_actions(source);
        assert_eq!(
            parsed[0].description.as_deref(),
            Some("first paragraph.\n\nsecond paragraph.")
        );

        let rendered = parsed[0].to_string();
        let reparsed = parse_actions(&rendered);
        assert_eq!(reparsed[0].description, parsed[0].description);
    }

    #[test]
    fn created_and_closed_times_are_written_back_as_written() {
        // Decision 52: an offset, a bare date and seconds survive; nothing is
        // rewritten into the formatting machine's local time.
        for line in [
            "[x] Offset written %2026-09-30T18:00+02:00 #01951111-0000-7000-8000-000000000001",
            "[x] Date only %2026-09-30 #01951111-0000-7000-8000-000000000002",
            "[ ] Seconds ^2026-09-01T09:15:30 #01951111-0000-7000-8000-000000000003",
            "[x] Both ^2026-09-01T09:15Z %2026-09-02T10:00 #01951111-0000-7000-8000-000000000004",
        ] {
            assert_eq!(parse_actions(line)[0].to_string(), line);
        }
    }

    #[cfg(feature = "formatting")] // writes canonical .actions
    #[test]
    fn test_reserved_chars_survive_in_description_and_refs() {
        // Description bodies and predecessor refs are freeform too — a literal
        // `$` in a description must not close the block, and a name-ref
        // predecessor must keep its sigils.
        use crate::workspace::actions::format::{OutputFormat, format};
        let mut action = Action::new("headline with $ and #42");
        action.description = Some("budget is $500; ratio 3:1; keep notes".to_string());
        action.predecessors = Some(vec![PredecessorRef {
            raw_ref: "buy $5 widget".to_string(),
            resolved_uuid: None,
        }]);

        let text = format(&vec![action.clone()], OutputFormat::Actions, None, None).unwrap();
        let parsed = parse_actions(&text);

        assert_eq!(parsed.len(), 1, "text was {text:?}");
        assert_eq!(parsed[0].name, action.name, "name; text {text:?}");
        assert_eq!(
            parsed[0].description, action.description,
            "description with literal $ did not round-trip; text {text:?}"
        );
        let preds = parsed[0].predecessors.as_ref().expect("predecessors");
        assert_eq!(
            preds[0].raw_ref, "buy $5 widget",
            "predecessor ref sigils did not round-trip; text {text:?}"
        );
    }
}
