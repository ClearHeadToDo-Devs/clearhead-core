#[cfg(test)]
mod cases {
    use super::super::*;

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
    fn resolves_plan_path_by_uuid() {
        let model = sample_model();
        let plan_id = Uuid::parse_str("11223344-0000-0000-0000-000000000003").unwrap();
        let short = &plan_id.to_string()[..8];
        let path = format!("build/{}", short);
        let target = resolve_reference(&model, &path, &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Plan(plan_id));
    }

    #[test]
    fn path_selection_applies_uuid_precedence_across_entity_types() {
        let mut model = sample_model();
        model.charters[1].alias = Some("1122".to_string());
        let plan_id = model.charters[0].plans[0].id;

        let target = resolve_reference(&model, "build/1122", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Plan(plan_id));
    }

    #[test]
    fn unscoped_selection_applies_uuid_precedence_across_entity_types() {
        let mut model = sample_model();
        model.charters[0].alias = Some("dead".to_string());
        let action_id = model.charters[0].actions[0].id;

        let target = resolve_reference(&model, "dead", &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Action(action_id));
    }

    #[test]
    fn resolves_act_in_plan_path() {
        let model = sample_model();
        let plan_id = Uuid::parse_str("11223344-0000-0000-0000-000000000003").unwrap();
        let action_id = Uuid::parse_str("deadbeef-0000-0000-0000-000000000005").unwrap();
        let plan_short = &plan_id.to_string()[..8];
        let action_short = &action_id.to_string()[..8];
        let path = format!("build/{}/{}", plan_short, action_short);
        let target = resolve_reference(&model, &path, &ReferenceOptions::default()).unwrap();
        assert_eq!(target, ReferenceTarget::Action(action_id));
    }

    #[test]
    fn resolves_plan_prefix_globally_by_uuid() {
        let model = sample_model();
        let plan_id = Uuid::parse_str("11223344-0000-0000-0000-000000000003").unwrap();
        let short = &plan_id.to_string()[..8];
        let input = format!("p:{}", short);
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

        let model = sample_model();
        let workspaces = [("primary", &model)];
        let mismatch = resolve_reference_in_workspaces(
            &workspaces,
            "p:build/dead",
            &ReferenceOptions::default(),
        )
        .unwrap_err();
        assert_eq!(mismatch.kind(), ReferenceErrorKind::TypeMismatch);

        let mut valid = sample_model();
        let plan_id = Uuid::parse_str("deadbeef-0000-0000-0000-000000000005").unwrap();
        valid.charters[0].actions.clear();
        valid.charters[0]
            .plans
            .push(make_plan(plan_id, "matching-plan"));
        let workspaces = [("mismatch", &model), ("valid", &valid)];
        let (workspace, target) = resolve_reference_in_workspaces(
            &workspaces,
            "p:build/dead",
            &ReferenceOptions::default(),
        )
        .unwrap();
        assert_eq!(workspace, "valid");
        assert_eq!(target, ReferenceTarget::Plan(plan_id));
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
            &format!("a:{}", long_prefix),
            &ReferenceOptions::default(),
        )
        .unwrap();
        assert_eq!(target, ReferenceTarget::Action(action_id));
    }

    #[test]
    fn canonical_uuid_matching_accepts_four_or_more_hex_digits_and_hyphens() {
        let id = Uuid::parse_str("deadbeef-1234-5678-9abc-000000000005").unwrap();
        assert_eq!(
            match_uuid_reference(id, "dead"),
            Some(ReferenceMatch::ShortUuid)
        );
        assert_eq!(
            match_uuid_reference(id, "DEADBEEF-1234"),
            Some(ReferenceMatch::ShortUuid)
        );
        assert_eq!(match_uuid_reference(id, "dea"), None);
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
            select_reference(&actions, "dead"),
            ReferenceSelection::Ambiguous {
                indices: vec![0, 1],
                matched_by: ReferenceMatch::ShortUuid,
            }
        );
    }

    #[test]
    fn selection_applies_identity_before_alias_across_the_collection() {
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
                index: 1,
                matched_by: ReferenceMatch::ShortUuid,
            }
        );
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
