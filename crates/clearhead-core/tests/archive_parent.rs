// Frontmatter contract and approval provenance: docs/reference-resolution.md,
// "Frontmatter field contract" (=frontmatter-uuid-ref, platform b26e705).
use clearhead_core::{
    Action, Charter, DomainModel, Objective,
    rdf::{self, app},
    reference::{
        ReferenceErrorKind, ReferenceOptions, ReferenceTarget, filter_model_for_charter,
        match_uuid_reference, resolve_reference,
    },
    workspace::{
        MarkdownCharter, archive_charter_subtree, charter::parse_charter,
        materialize_archive_parent, objective::parse_objective, resolve_archive_parent_uuid,
    },
};
use oxrdf::{NamedNode, Quad};
use uuid::Uuid;

fn charter(id: Uuid, fields: &str) -> Charter {
    parse_charter(&format!("---\nid: {id}\n{fields}---\n# Charter\n"))
        .unwrap()
        .into_charter(id)
}

fn assert_edge(quads: &[Quad], subject: Uuid, predicate: &str, object: Uuid) {
    assert!(
        quads.contains(&Quad::new(
            NamedNode::new(format!("urn:uuid:{subject}")).unwrap(),
            NamedNode::new(format!("{}{predicate}", app::APP_NS)).unwrap(),
            NamedNode::new(format!("urn:uuid:{object}")).unwrap(),
            rdf::transient_graph_name(),
        )),
        "missing {subject} {predicate} {object}"
    );
}

fn project(model: &DomainModel) -> Vec<Quad> {
    app::project_app(
        model,
        &app::Locations::default(),
        None,
        &chrono::Utc,
        rdf::transient_graph_name(),
    )
    .unwrap()
}

#[test]
fn frontmatter_parent_forms_preserve_hierarchy_paths_filters_and_rdf() {
    let parent_id = Uuid::from_u128(1);
    let child_id = Uuid::from_u128(2);
    let predecessor_id = Uuid::from_u128(3);
    let parent = charter(
        parent_id,
        &format!("alias: parent\nbase:\n  predecessors:\n    - {predecessor_id}\n"),
    );
    for parent_value in [
        parent_id.to_string(),
        parent_id.simple().to_string(),
        format!("'#{parent_id}'"),
        "PARENT".into(),
    ] {
        let mut child = charter(child_id, &format!("alias: child\nparent: {parent_value}\n"));
        assert!(!child.is_root());
        assert_eq!(
            child.parent_in(std::slice::from_ref(&parent)),
            Some(&parent),
            "parent: {parent_value}"
        );
        let action = Action::new("Inherit the parent's prerequisite");
        let action_id = action.id;
        child.actions.push(action);
        let model = DomainModel {
            charters: vec![parent.clone(), child],
            ..Default::default()
        };
        assert_eq!(
            filter_model_for_charter(&model, parent_id, true)
                .charters
                .len(),
            2
        );
        assert_eq!(
            resolve_reference(&model, "parent/child", &ReferenceOptions::default()).unwrap(),
            ReferenceTarget::Charter(child_id)
        );
        let quads = project(&model);
        assert_edge(&quads, child_id, "partOf", parent_id);
        assert_edge(&quads, action_id, "waitsOn", predecessor_id);

        // Frontmatter's exception must not leak into CLI/.actions references.
        assert!(
            resolve_reference(&model, &parent_id.to_string(), &ReferenceOptions::default())
                .is_err()
        );
    }
}

#[test]
fn materialized_parent_survives_parsing_and_resolves_for_the_next_archive() {
    let parent_id = Uuid::from_u128(1);
    let child_id = Uuid::from_u128(2);
    let mut parent = MarkdownCharter::from(charter(parent_id, "alias: parent\n"));
    parent.md_file = Some("parent.md".into());

    for edge in [
        String::new(),
        "parent: parent\n".into(),
        format!("parent: '#{parent_id}'\n"),
        format!("parent: {parent_id}\n"),
    ] {
        let content = format!("---\nid: {child_id}\n{edge}---\n# Child\n");
        let materialized = materialize_archive_parent(&content, &parent_id).unwrap_or(content);
        assert!(materialized.contains(&format!("\nparent: {parent_id}\n")));
        let child = parse_charter(&materialized).unwrap().into_charter(child_id);
        assert_eq!(
            child.parent.as_deref(),
            Some(parent_id.to_string().as_str())
        );
        let domain_parent = Charter::from(parent.clone());
        assert_eq!(
            child.parent_in(std::slice::from_ref(&domain_parent)),
            Some(&domain_parent)
        );
        let charters = vec![parent.clone(), MarkdownCharter::from(child.clone())];
        assert_eq!(
            resolve_archive_parent_uuid(child.parent.as_deref().unwrap(), &charters),
            Some(parent_id)
        );
        assert_eq!(archive_charter_subtree(&charters, &parent).len(), 2);
        assert!(materialize_archive_parent(&materialized, &parent_id).is_none());
        assert_edge(
            &project(&DomainModel {
                charters: charters.into_iter().map(Charter::from).collect(),
                ..Default::default()
            }),
            child_id,
            "partOf",
            parent_id,
        );
    }
}

#[test]
fn frontmatter_objectives_accept_aliases_and_full_bare_ids() {
    let objective_id = Uuid::from_u128(4);
    let charter_id = Uuid::from_u128(5);
    let child_objective_id = Uuid::from_u128(6);
    let objective = parse_objective(
        &format!("---\nid: {objective_id}\nalias: goal\n---\n# Goal\n"),
        None,
    )
    .unwrap();
    for value in [
        objective_id.to_string(),
        objective_id.simple().to_string(),
        format!("'#{objective_id}'"),
        "GOAL".into(),
    ] {
        let charter = charter(charter_id, &format!("objectives:\n  - {value}\n"));
        let child_objective = parse_objective(
            &format!("---\nid: {child_objective_id}\nparent: {value}\n---\n# Child\n"),
            None,
        )
        .unwrap();
        let model = DomainModel {
            charters: vec![charter.clone()],
            objectives: vec![objective.clone(), child_objective],
        };
        assert_eq!(model.objectives_of(&charter), vec![&objective], "{value}");
        let quads = project(&model);
        assert_edge(&quads, charter_id, "serves", objective_id);
        assert_edge(&quads, child_objective_id, "partOf", objective_id);
    }
    assert!(
        Objective::resolve_reference("0000", std::slice::from_ref(&objective)).is_none(),
        "bare prefixes are not IDs"
    );
    assert!(Objective::resolve_reference("Goal title", std::slice::from_ref(&objective)).is_none());
}

#[test]
fn bare_parent_prefixes_match_only_aliases_not_uuid_identity() {
    let id: Uuid = "deadbeef-0123-4567-89ab-cdef01234567".parse().unwrap();
    let parent = charter(id, "alias: root\n");
    let hex = id.simple().to_string();
    for length in [4, 8, 12, 31] {
        let prefix = &hex[..length];
        let child = charter(Uuid::from_u128(2), &format!("parent: {prefix}\n"));
        assert!(
            child.parent_in(std::slice::from_ref(&parent)).is_none(),
            "bare prefix: {prefix}"
        );
        let mut persisted_parent = MarkdownCharter::from(parent.clone());
        persisted_parent.md_file = Some("parent.md".into());
        assert_eq!(
            resolve_archive_parent_uuid(prefix, &[persisted_parent]),
            None
        );
        let model = DomainModel {
            charters: vec![parent.clone(), child.clone()],
            ..Default::default()
        };
        assert_eq!(filter_model_for_charter(&model, id, true).charters.len(), 1);

        // A UUID-shaped alias remains usable, without identifying the UUID
        // whose leading digits happen to be identical.
        let alias_id = Uuid::from_u128(3);
        let alias_parent = charter(alias_id, &format!("alias: {}\n", prefix.to_uppercase()));
        assert_eq!(
            child.parent_in(&[parent.clone(), alias_parent.clone()]),
            Some(&alias_parent)
        );
        let mut persisted_alias = MarkdownCharter::from(alias_parent.clone());
        persisted_alias.md_file = Some("alias.md".into());
        assert_eq!(
            resolve_archive_parent_uuid(
                prefix,
                &[MarkdownCharter::from(parent.clone()), persisted_alias]
            ),
            Some(alias_id)
        );
        assert_edge(
            &project(&DomainModel {
                charters: vec![parent.clone(), alias_parent, child.clone()],
                ..Default::default()
            }),
            child.id,
            "partOf",
            alias_id,
        );
    }
}

#[test]
fn existing_full_bare_parent_needs_no_archive_rewrite() {
    let id: Uuid = "deadbeef-0123-4567-89ab-cdef01234567".parse().unwrap();
    let content = format!("---\n# Keep this comment\nparent: {id}\nalias: child\n---\n# Child\n");
    assert!(materialize_archive_parent(&content, &id).is_none());
    assert_eq!(
        parse_charter(&content).unwrap().parent,
        Some(id.to_string())
    );
}

#[test]
fn uuid_sigils_reject_braced_and_urn_forms_but_accept_spec_forms() {
    let id: Uuid = "deadbeef-0000-0000-0000-000000000001".parse().unwrap();
    let model = DomainModel {
        charters: vec![charter(id, "alias: parent\n")],
        ..Default::default()
    };
    for invalid in [format!("#{{{id}}}"), format!("#urn:uuid:{id}")] {
        assert_eq!(match_uuid_reference(id, &invalid), None);
        assert_eq!(
            resolve_reference(&model, &invalid, &ReferenceOptions::default())
                .unwrap_err()
                .kind(),
            ReferenceErrorKind::InvalidSyntax
        );
    }
    for valid in [
        format!("#{id}"),
        format!("#{}", id.simple()),
        "#DEADBEEF".into(),
    ] {
        assert!(match_uuid_reference(id, &valid).is_some());
        assert_eq!(
            resolve_reference(&model, &valid, &ReferenceOptions::default()).unwrap(),
            ReferenceTarget::Charter(id)
        );
    }
}
