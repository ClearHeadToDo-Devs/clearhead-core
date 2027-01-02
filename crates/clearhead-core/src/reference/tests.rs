#[cfg(test)]
mod cases {
    use super::super::*;

    #[test]
    fn uuid_arguments_are_recognized_by_syntax_in_any_scheme_case() {
        let id = "01951111-cfa6-718d-b303-d7107f4005b3";
        for input in [
            format!("#{id}"),
            "#0195".to_string(),
            "#zz".to_string(),
            format!("urn:uuid:{id}"),
            format!("URN:UUID:{id}"),
            format!(" Urn:Uuid:{id} "),
            "urn:uuid:0195".to_string(),
            id.to_string(),
        ] {
            assert!(is_uuid_argument(&input), "{input}");
        }
        for input in ["work", "work/task", "0195", "urn-uuid", "a:work"] {
            assert!(!is_uuid_argument(input), "{input}");
        }
    }

    #[test]
    fn frontmatter_selection_reports_ambiguity_for_archive_candidates() {
        let mut charters: Vec<_> = [
            "01951111-0000-7000-8000-000000000001",
            "01952222-0000-7000-8000-000000000002",
        ]
        .into_iter()
        .map(|id| {
            MarkdownCharter::from(Charter {
                id: id.parse().unwrap(),
                alias: Some("duplicate".into()),
                ..Default::default()
            })
        })
        .collect();
        for _ in 0..2 {
            for (reference, matched_by) in [
                ("#0195", ReferenceMatch::ShortUuid),
                ("DUPLICATE", ReferenceMatch::Alias),
            ] {
                assert_eq!(
                    select_frontmatter_reference(&charters, reference),
                    ReferenceSelection::Ambiguous {
                        indices: vec![0, 1],
                        matched_by,
                    }
                );
                assert!(resolve_frontmatter_reference(&charters, reference).is_none());
            }
            assert_eq!(
                select_frontmatter_reference(&charters, "missing"),
                ReferenceSelection::NotFound
            );
            charters.reverse();
        }
    }

    fn argument_charters() -> Vec<Charter> {
        [
            ("01951111-cfa6-718d-b303-d7107f4005b3", "home"),
            ("01952222-0000-7000-8000-000000000002", "work"),
        ]
        .into_iter()
        .map(|(id, alias)| Charter {
            id: id.parse().unwrap(),
            alias: Some(alias.into()),
            ..Default::default()
        })
        .collect()
    }

    #[test]
    fn urn_uuid_with_a_full_uuid_is_a_uuid_reference() {
        let id: Uuid = "01951111-cfa6-718d-b303-d7107f4005b3".parse().unwrap();
        for input in [
            "urn:uuid:01951111-cfa6-718d-b303-d7107f4005b3",
            "URN:UUID:01951111-CFA6-718D-B303-D7107F4005B3",
        ] {
            assert_eq!(
                match_entity_reference(id, None, input),
                Some(ReferenceMatch::FullUuid),
                "{input}"
            );
        }
        assert_eq!(match_entity_reference(id, None, "urn:uuid:01951111"), None);
        assert_eq!(
            select_reference(
                &argument_charters(),
                "urn:uuid:01951111-cfa6-718d-b303-d7107f4005b3"
            ),
            ReferenceSelection::Unique {
                index: 0,
                matched_by: ReferenceMatch::FullUuid
            }
        );
    }

    #[test]
    fn resolve_reference_accepts_urn_uuid_and_rejects_urn_prefixes() {
        let model = sample_model();
        let charter = model.charters[0].id;
        assert_eq!(
            resolve_reference(
                &model,
                &format!("urn:uuid:{charter}"),
                &ReferenceOptions::default()
            )
            .unwrap(),
            ReferenceTarget::Charter(charter)
        );
        let err = resolve_reference(&model, "urn:uuid:12345678", &ReferenceOptions::default())
            .unwrap_err();
        assert_eq!(err.kind(), ReferenceErrorKind::InvalidSyntax);
        assert!(err.to_string().contains("full UUID"), "{err}");
    }

    #[test]
    fn argument_selection_takes_sigil_and_urn_forms_and_aliases() {
        let charters = argument_charters();
        for (input, index) in [
            ("#0195111", 0),
            ("#01952222-0000-7000-8000-000000000002", 1),
            ("urn:uuid:01951111-cfa6-718d-b303-d7107f4005b3", 0),
            ("work", 1),
        ] {
            assert!(
                matches!(
                    select_argument_reference(&charters, input),
                    Ok(ReferenceSelection::Unique { index: i, .. }) if i == index
                ),
                "{input}"
            );
        }
        assert_eq!(
            select_argument_reference(&charters, "missing").unwrap(),
            ReferenceSelection::NotFound
        );
    }

    #[test]
    fn argument_selection_rejects_malformed_uuid_references() {
        let charters = argument_charters();
        for input in ["urn:uuid:01951111", "#019", "#0195zz"] {
            let err = select_argument_reference(&charters, input).unwrap_err();
            assert_eq!(err.kind(), ReferenceErrorKind::InvalidSyntax, "{input}");
        }
    }

    #[test]
    fn bare_uuid_prefix_argument_errors_with_a_quoted_sigil_hint() {
        let charters = argument_charters();
        for input in ["01951111", "01951111-cfa6-718d-b303-d7107f4005b3"] {
            let err = select_argument_reference(&charters, input).unwrap_err();
            assert_eq!(err.kind(), ReferenceErrorKind::NotFound, "{input}");
            let message = err.to_string();
            assert!(message.contains(&format!("'#{input}'")), "{message}");
            assert!(message.contains("shell comment"), "{message}");
            assert!(
                message.contains("urn:uuid:01951111-cfa6-718d-b303-d7107f4005b3"),
                "{message}"
            );
        }
        // An all-hex alias still wins: a bare argument is an alias first.
        let mut aliased = argument_charters();
        aliased[1].alias = Some("0195".into());
        assert!(matches!(
            select_argument_reference(&aliased, "0195"),
            Ok(ReferenceSelection::Unique { index: 1, .. })
        ));
        // A hex word matching no UUID is simply not found.
        assert_eq!(
            select_argument_reference(&charters, "beef").unwrap(),
            ReferenceSelection::NotFound
        );
    }

    #[test]
    fn resolve_reference_not_found_hints_at_a_bare_uuid_prefix() {
        let model = sample_model();
        let err = resolve_reference(&model, "12345678", &ReferenceOptions::default()).unwrap_err();
        assert_eq!(err.kind(), ReferenceErrorKind::NotFound);
        assert!(err.to_string().contains("'#12345678'"), "{err}");
    }

    fn make_plan(id: Uuid, name: &str) -> Plan {
        Plan {
            id,
            name: name.to_string(),
            ..Default::default()
        }
    }

    fn make_action(id: Uuid, plan_id: Uuid) -> Action {
        Action {
            id,
            name: "action".to_string(),
            plan_id: Some(plan_id),
            ..Default::default()
        }
    }

    fn sample_model() -> DomainModel {
        let charter_id = Uuid::parse_str("12345678-0000-0000-0000-000000000001").unwrap();
        let child_charter_id = Uuid::parse_str("abcdef12-0000-0000-0000-000000000002").unwrap();
        let implicit_charter_id = Uuid::parse_str("abcdef12-0000-0000-0000-000000000099").unwrap();
        let plan_id = Uuid::parse_str("11223344-0000-0000-0000-000000000003").unwrap();
        let subplan_id = Uuid::parse_str("55667788-0000-0000-0000-000000000004").unwrap();
        let action_id = Uuid::parse_str("deadbeef-0000-0000-0000-000000000005").unwrap();

        let plan = make_plan(plan_id, "core");

        let subplan = make_plan(subplan_id, "resolver");

        let charter = Charter {
            base: None,
            predecessors: vec![],
            id: charter_id,
            title: "Build".to_string(),
            description: None,
            alias: Some("build".to_string()),
            parent: None,
            objectives: None,
            state: None,
            habits: vec![],
            plans: vec![plan, subplan],
            actions: vec![make_action(action_id, plan_id)],
        };

        let child_charter = Charter {
            base: None,
            predecessors: vec![],
            id: child_charter_id,
            title: "Observability".to_string(),
            description: None,
            alias: Some("obs".to_string()),
            habits: vec![],
            parent: Some("build".to_string()),
            objectives: None,
            state: None,
            plans: vec![],
            actions: vec![],
        };

        let implicit_charter = Charter {
            base: None,
            predecessors: vec![],
            id: implicit_charter_id,
            title: "".to_string(),
            description: None,
            alias: Some("implicit".to_string()),
            habits: vec![],
            parent: None,
            objectives: None,
            state: None,
            plans: vec![],
            actions: vec![],
        };

        DomainModel {
            objectives: vec![],
            charters: vec![charter, child_charter, implicit_charter],
        }
    }

    #[test]
    fn resolves_charter_alias_case_insensitive() {
        let model = sample_model();
        let target = resolve_reference(&model, "BUILD", &ReferenceOptions::default()).unwrap();
        assert_eq!(
            target,
            ReferenceTarget::Charter(
                Uuid::parse_str("12345678-0000-0000-0000-000000000001").unwrap()
            )
        );
    }

    #[test]
    fn resolves_plan_by_uuid() {
        let model = sample_model();
        let plan_id = Uuid::parse_str("11223344-0000-0000-0000-000000000003").unwrap();
        let short = &plan_id.to_string()[..8];
        let path = format!("#{}", short);
        let target = resolve_reference(&model, &path, &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Plan(plan_id));
    }

    #[test]
    fn argument_paths_resolve_through_the_hierarchy() {
        let mut model = sample_model();
        let task = Uuid::now_v7();
        model.charters[1] = Charter {
            actions: vec![Action {
                id: task,
                alias: Some("task".into()),
                ..Default::default()
            }],
            ..model.charters[1].clone()
        };
        let workspaces = [("primary", &model)];
        for path in ["build/obs/task", "/build/obs/task", "a:build/obs/task"] {
            assert_eq!(
                resolve_argument_path(&workspaces, path).unwrap(),
                Some(ReferenceTarget::Action(task)),
                "{path}"
            );
        }
        assert_eq!(
            resolve_argument_path(&workspaces, "build/obs").unwrap(),
            Some(ReferenceTarget::Charter(model.charters[1].id))
        );
        // Not a path, or a path that names nothing: the caller decides.
        for input in ["task", "/task", "obs/", "build/missing", "fix a/b"] {
            assert_eq!(
                resolve_argument_path(&workspaces, input).unwrap(),
                None,
                "{input}"
            );
        }
        let error = resolve_argument_path(&workspaces, "build/#dead").unwrap_err();
        assert_eq!(error.kind(), ReferenceErrorKind::InvalidSyntax);
    }

    #[test]
    fn path_segments_are_aliases_even_when_all_hex() {
        let mut model = sample_model();
        model.charters[1].alias = Some("1122".to_string());
        let target = resolve_reference(&model, "build/1122", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Charter(model.charters[1].id));
    }

    #[test]
    fn sigil_selects_uuid_and_bare_text_selects_alias() {
        let mut model = sample_model();
        model.charters[0].alias = Some("dead".to_string());
        let action_id = model.charters[0].actions[0].id;

        let target = resolve_reference(&model, "#dead", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Action(action_id));
        let target = resolve_reference(&model, "dead", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Charter(model.charters[0].id));
    }

    #[test]
    fn uuid_references_cannot_be_path_segments() {
        let model = sample_model();
        let plan_id = Uuid::parse_str("11223344-0000-0000-0000-000000000003").unwrap();
        let action_id = Uuid::parse_str("deadbeef-0000-0000-0000-000000000005").unwrap();
        let plan_short = &plan_id.to_string()[..8];
        let action_short = &action_id.to_string()[..8];
        for path in [
            format!("build/#{}/{}", plan_short, action_short),
            "#1234/obs".to_string(),
            "build/#dead".to_string(),
            "#1234/".to_string(),
            "/#1234".to_string(),
        ] {
            let error = resolve_reference(&model, &path, &ReferenceOptions::default()).unwrap_err();
            assert_eq!(error.kind(), ReferenceErrorKind::InvalidSyntax, "{path}");
        }
    }

    #[test]
    fn resolves_plan_prefix_globally_by_uuid() {
        let model = sample_model();
        let plan_id = Uuid::parse_str("11223344-0000-0000-0000-000000000003").unwrap();
        let short = &plan_id.to_string()[..8];
        let input = format!("p:#{}", short);
        let target = resolve_reference(&model, &input, &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Plan(plan_id));
    }

    #[test]
    fn rejects_missing_prefix_value() {
        let model = sample_model();
        let err = resolve_reference(&model, "c:", &ReferenceOptions::default()).unwrap_err();
        assert_eq!(err.kind(), ReferenceErrorKind::InvalidSyntax);
        assert!(err.to_string().contains("prefix"));
    }

    #[test]
    fn rejects_empty_reference_with_typed_kind() {
        let err =
            resolve_reference(&DomainModel::new(), "  ", &ReferenceOptions::default()).unwrap_err();
        assert_eq!(err.kind(), ReferenceErrorKind::Empty);
        assert!(!err.is_ambiguous());
        assert_eq!(err.to_string(), "Reference cannot be empty");
    }

    #[test]
    fn finds_implicit_charter() {
        let model = sample_model();
        let target = resolve_reference(&model, "implicit", &ReferenceOptions::default()).unwrap();
        assert_eq!(
            target,
            ReferenceTarget::Charter(
                Uuid::parse_str("abcdef12-0000-0000-0000-000000000099").unwrap()
            )
        );
    }

    #[test]
    fn charter_prefix_resolves_a_child_alias_globally() {
        let model = sample_model();
        let target = resolve_reference(&model, "c:obs", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Charter(model.charters[1].id));
    }

    #[test]
    fn multi_workspace_returns_first_match() {
        let model = sample_model();
        let empty = DomainModel {
            objectives: vec![],
            charters: vec![],
        };
        let workspaces = [("secondary", &empty), ("primary", &model)];
        let (ws, target) =
            resolve_reference_in_workspaces(&workspaces, "build", &ReferenceOptions::default())
                .unwrap();
        assert_eq!(ws, "primary");
        assert_eq!(
            target,
            ReferenceTarget::Charter(
                Uuid::parse_str("12345678-0000-0000-0000-000000000001").unwrap()
            )
        );
    }

    #[test]
    fn multi_workspace_error_when_none_match() {
        let empty = DomainModel {
            objectives: vec![],
            charters: vec![],
        };
        let workspaces = [("a", &empty), ("b", &empty)];
        let err =
            resolve_reference_in_workspaces(&workspaces, "missing", &ReferenceOptions::default())
                .unwrap_err();
        assert_eq!(err.kind(), ReferenceErrorKind::NotFound);
        assert!(err.to_string().contains("missing"));
    }

    #[test]
    fn multi_workspace_preserves_typed_input_and_target_failures() {
        let no_workspaces = [];
        let empty =
            resolve_reference_in_workspaces(&no_workspaces, " ", &ReferenceOptions::default())
                .unwrap_err();
        assert_eq!(empty.kind(), ReferenceErrorKind::Empty);

        let invalid =
            resolve_reference_in_workspaces(&no_workspaces, "c:", &ReferenceOptions::default())
                .unwrap_err();
        assert_eq!(invalid.kind(), ReferenceErrorKind::InvalidSyntax);

        let mut model = sample_model();
        model.charters[0].actions[0].alias = Some("dead".to_string());
        let workspaces = [("primary", &model)];
        let mismatch = resolve_reference_in_workspaces(
            &workspaces,
            "c:build/dead",
            &ReferenceOptions::default(),
        )
        .unwrap_err();
        assert_eq!(mismatch.kind(), ReferenceErrorKind::TypeMismatch);

        let mut valid = sample_model();
        valid.charters[1].alias = Some("dead".to_string());
        let charter_id = valid.charters[1].id;
        let workspaces = [("mismatch", &model), ("valid", &valid)];
        let (workspace, target) = resolve_reference_in_workspaces(
            &workspaces,
            "c:build/dead",
            &ReferenceOptions::default(),
        )
        .unwrap();
        assert_eq!(workspace, "valid");
        assert_eq!(target, ReferenceTarget::Charter(charter_id));
    }

    #[test]
    fn ambiguity_does_not_fall_through_to_a_different_entity_type() {
        let mut model = sample_model();
        let mut duplicate = model.charters[0].clone();
        duplicate.id = Uuid::parse_str("12345678-ffff-ffff-ffff-ffffffffffff").unwrap();
        model.charters.push(duplicate);

        let err = resolve_reference(&model, "build", &ReferenceOptions::default()).unwrap_err();
        assert!(err.to_string().contains("Ambiguous reference"));
    }

    #[test]
    fn ambiguity_in_an_earlier_workspace_does_not_fall_through_to_a_later_one() {
        let mut ambiguous = sample_model();
        let mut duplicate = ambiguous.charters[0].clone();
        duplicate.id = Uuid::parse_str("12345678-ffff-ffff-ffff-ffffffffffff").unwrap();
        ambiguous.charters.push(duplicate);
        let valid = sample_model();
        let workspaces = [("ambiguous", &ambiguous), ("valid", &valid)];

        let err =
            resolve_reference_in_workspaces(&workspaces, "build", &ReferenceOptions::default())
                .unwrap_err();
        assert_eq!(err.kind(), ReferenceErrorKind::Ambiguous);
        assert!(err.is_ambiguous());
        assert!(err.to_string().contains("Ambiguous reference"));
    }

    #[test]
    fn short_uuid_prefix_longer_than_eight_resolves() {
        let model = sample_model();
        let action_id = Uuid::parse_str("deadbeef-0000-0000-0000-000000000005").unwrap();
        let long_prefix = &action_id.to_string().replace('-', "")[..12];
        let target = resolve_reference(
            &model,
            &format!("a:#{}", long_prefix),
            &ReferenceOptions::default(),
        )
        .unwrap();
        assert_eq!(target, ReferenceTarget::Action(action_id));
    }

    #[test]
    fn canonical_uuid_matching_requires_sigil_and_four_or_more_hex_digits() {
        let id = Uuid::parse_str("deadbeef-1234-5678-9abc-000000000005").unwrap();
        assert_eq!(
            match_uuid_reference(id, "#dead"),
            Some(ReferenceMatch::ShortUuid)
        );
        assert_eq!(
            match_uuid_reference(id, "#DEADBEEF1234"),
            Some(ReferenceMatch::ShortUuid)
        );
        assert_eq!(match_uuid_reference(id, "#dea"), None);
        assert_eq!(match_uuid_reference(id, "dead"), None);
        assert_eq!(match_uuid_reference(id, "#deadbeef-1234"), None);
        assert_eq!(
            match_uuid_reference(id, &format!("#{id}")),
            Some(ReferenceMatch::FullUuid)
        );
    }

    #[test]
    fn canonical_alias_matching_is_exact_and_case_insensitive() {
        let id = Uuid::parse_str("deadbeef-1234-5678-9abc-000000000005").unwrap();
        assert_eq!(
            match_entity_reference(id, Some("Deploy"), "DEPLOY"),
            Some(ReferenceMatch::Alias)
        );
        assert_eq!(match_entity_reference(id, Some("Deploy"), "depl"), None);
    }

    #[test]
    fn selection_reports_ambiguous_short_uuid_prefixes() {
        let actions = vec![
            Action {
                id: Uuid::parse_str("dead0000-0000-0000-0000-000000000001").unwrap(),
                ..Default::default()
            },
            Action {
                id: Uuid::parse_str("deadffff-0000-0000-0000-000000000002").unwrap(),
                ..Default::default()
            },
        ];
        assert_eq!(
            select_reference(&actions, "#dead"),
            ReferenceSelection::Ambiguous {
                indices: vec![0, 1],
                matched_by: ReferenceMatch::ShortUuid,
            }
        );
    }

    #[test]
    fn selection_has_no_fallback_between_uuid_and_alias() {
        let identity = Uuid::parse_str("deadbeef-0000-0000-0000-000000000001").unwrap();
        let actions = vec![
            Action {
                alias: Some("deadbeef".to_string()),
                ..Default::default()
            },
            Action {
                id: identity,
                ..Default::default()
            },
        ];
        assert_eq!(
            select_reference(&actions, "deadbeef"),
            ReferenceSelection::Unique {
                index: 0,
                matched_by: ReferenceMatch::Alias,
            }
        );
        assert_eq!(
            select_reference(&actions, "#deadbeef"),
            ReferenceSelection::Unique {
                index: 1,
                matched_by: ReferenceMatch::ShortUuid,
            }
        );
    }

    #[test]
    fn bare_uuid_prefixes_and_names_do_not_resolve() {
        let model = sample_model();
        for input in [
            "deadbeef",
            "deadbeef-0000-0000-0000-000000000005",
            "core",
            "Observability",
            "action",
        ] {
            let error = resolve_reference(&model, input, &ReferenceOptions::default()).unwrap_err();
            assert_eq!(error.kind(), ReferenceErrorKind::NotFound, "{input}");
        }
    }

    #[test]
    fn hex_alias_can_head_a_path_without_matching_a_uuid() {
        let mut model = sample_model();
        model.charters[0].alias = Some("deadbeef".to_string());
        model.charters[0].actions[0].alias = Some("sub".to_string());
        let target =
            resolve_reference(&model, "deadbeef/sub", &ReferenceOptions::default()).unwrap();
        assert_eq!(
            target,
            ReferenceTarget::Action(model.charters[0].actions[0].id)
        );
    }

    #[test]
    fn malformed_uuid_references_are_invalid_even_without_candidates() {
        for input in [
            "#",
            "#dea",
            "#ship",
            "#é",
            "#💥",
            "#deadZ",
            "# dead",
            "#dead-beef",
            "#deadbeef0000000000000000000000000",
            "a:#xyz",
        ] {
            let error = resolve_reference(&DomainModel::new(), input, &ReferenceOptions::default())
                .unwrap_err();
            assert_eq!(error.kind(), ReferenceErrorKind::InvalidSyntax, "{input}");
            let error = resolve_reference_in_workspaces(&[], input, &ReferenceOptions::default())
                .unwrap_err();
            assert_eq!(error.kind(), ReferenceErrorKind::InvalidSyntax, "{input}");
        }
    }

    #[test]
    fn uuid_syntax_never_falls_back_to_alias() {
        let mut model = sample_model();
        model.charters[0].alias = Some("#face".to_string());
        let error = resolve_reference(&model, "#face", &ReferenceOptions::default()).unwrap_err();
        assert_eq!(error.kind(), ReferenceErrorKind::NotFound);
        model.charters[0].alias = Some(model.charters[0].actions[0].id.to_string());
        let target = resolve_reference(
            &model,
            &model.charters[0].actions[0].id.to_string(),
            &ReferenceOptions::default(),
        )
        .unwrap();
        assert_eq!(target, ReferenceTarget::Charter(model.charters[0].id));
    }

    #[test]
    fn uuid_ambiguity_is_independent_of_entity_type_and_collection_order() {
        let mut model = sample_model();
        model.charters[0].plans[0].id = model.charters[0].actions[0].id;
        for _ in 0..2 {
            let error =
                resolve_reference(&model, "#DEAD", &ReferenceOptions::default()).unwrap_err();
            assert_eq!(error.kind(), ReferenceErrorKind::Ambiguous);
            model.charters.reverse();
        }
    }

    #[test]
    fn resolves_action_alias() {
        let mut model = sample_model();
        model.charters[0].actions[0].alias = Some("ship".to_string());
        let action_id = model.charters[0].actions[0].id;
        let target = resolve_reference(&model, "a:SHIP", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Action(action_id));
    }

    #[test]
    fn resolves_path_scoped_action_aliases() {
        let mut model = sample_model();
        let root_id = model.charters[0].actions[0].id;
        model.charters[0].actions[0].alias = Some("deploy".to_string());
        let child_id = Uuid::parse_str("feedface-0000-0000-0000-000000000006").unwrap();
        let mut child = make_action(child_id, model.charters[0].plans[0].id);
        child.parent_id = Some(root_id);
        child.alias = Some("verify".to_string());
        model.charters[0].actions.push(child);

        let target =
            resolve_reference(&model, "build/deploy/verify", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Action(child_id));
    }
}
