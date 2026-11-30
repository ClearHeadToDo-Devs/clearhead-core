use clearhead_core::{
    Action, Charter, DomainModel,
    rdf::{self, app},
    reference::{ReferenceOptions, filter_model_for_charter, resolve_reference},
    workspace::{
        MarkdownCharter, archive_charter_subtree, charter::parse_charter,
        has_terminal_archive_ancestor, objective::parse_objective, resolve_archive_parent_uuid,
        state_coherence_findings,
    },
};
use oxrdf::Quad;
use uuid::Uuid;

fn charter(id: &str, fields: &str) -> Charter {
    parse_charter(&format!("---\nid: {id}\n{fields}---\n# Charter\n"))
        .unwrap()
        .into_charter(id.parse().unwrap())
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

fn assert_no_links(quads: &[Quad], subject: Uuid, predicates: &[&str]) {
    for quad in quads {
        assert!(
            quad.subject.to_string() != format!("<urn:uuid:{subject}>")
                || !predicates
                    .iter()
                    .any(|p| quad.predicate.as_str() == format!("{}{p}", app::APP_NS)),
            "unexpected link: {quad}"
        );
    }
}

fn parent_model(reference: &str, reverse: bool) -> DomainModel {
    let base_id = Uuid::from_u128(42);
    let fields =
        format!("alias: duplicate\nstate: Closed\nbase:\n  predecessors:\n    - {base_id}\n");
    let mut first = charter("01951111-0000-7000-8000-000000000001", &fields);
    let mut second = charter("01952222-0000-7000-8000-000000000002", &fields);
    if reference != "duplicate" {
        first.alias = Some("first".into());
        second.alias = Some("second".into());
    }
    let mut child = charter(
        "aabbccdd-0000-7000-8000-000000000003",
        &format!("alias: child\nstate: Active\nparent: '{reference}'\n"),
    );
    child
        .actions
        .push(Action::new("Must not inherit either base"));
    let mut charters = vec![first, second, child];
    if reverse {
        charters.reverse();
    }
    DomainModel {
        charters,
        ..Default::default()
    }
}

#[test]
fn ambiguous_parent_is_not_a_child_of_either_charter_or_a_path_target() {
    for reference in ["#0195", "duplicate", "missing", "#ffff"] {
        for reverse in [false, true] {
            let model = parent_model(reference, reverse);
            let child = model
                .charters
                .iter()
                .find(|c| c.alias.as_deref() == Some("child"))
                .unwrap();
            for parent in model.charters.iter().filter(|c| c.id != child.id) {
                assert_eq!(
                    filter_model_for_charter(&model, parent.id, true)
                        .charters
                        .len(),
                    1,
                    "{reference}"
                );
                assert!(
                    resolve_reference(
                        &model,
                        &format!("{}/child", parent.alias.as_deref().unwrap()),
                        &ReferenceOptions::default()
                    )
                    .is_err()
                );
            }
        }
    }
}

#[test]
fn ambiguous_parent_has_no_rdf_part_of_or_inherited_base() {
    for reference in ["#0195", "duplicate", "missing", "#ffff"] {
        for reverse in [false, true] {
            let model = parent_model(reference, reverse);
            let child = model
                .charters
                .iter()
                .find(|c| c.alias.as_deref() == Some("child"))
                .unwrap();
            let quads = project(&model);
            assert_no_links(&quads, child.id, &["partOf"]);
            assert_no_links(&quads, child.actions[0].id, &["waitsOn"]);
        }
    }
}

#[test]
fn ambiguous_parent_stops_doctor_and_archive_ancestry() {
    for reference in ["#0195", "duplicate", "missing", "#ffff"] {
        for reverse in [false, true] {
            let model = parent_model(reference, reverse);
            let charters: Vec<_> = model
                .charters
                .into_iter()
                .map(|c| {
                    let mut c = MarkdownCharter::from(c);
                    c.md_file = Some(format!("{}.md", c.id).into());
                    c
                })
                .collect();
            assert!(
                state_coherence_findings(&charters).is_empty(),
                "{reference}"
            );
            let child = charters
                .iter()
                .find(|c| c.alias.as_deref() == Some("child"))
                .unwrap();
            assert_eq!(resolve_archive_parent_uuid(reference, &charters), None);
            assert!(!has_terminal_archive_ancestor(child, &charters));
            for parent in charters.iter().filter(|c| c.id != child.id) {
                assert_eq!(archive_charter_subtree(&charters, parent).len(), 1);
            }
        }
    }
}

#[test]
fn ambiguous_objectives_have_no_domain_or_rdf_links() {
    for reference in ["#0195", "duplicate", "missing", "#ffff"] {
        for reverse in [false, true] {
            let mut objectives: Vec<_> = [
                "01951111-0000-7000-8000-000000000001",
                "01952222-0000-7000-8000-000000000002",
            ]
            .into_iter()
            .map(|id| {
                parse_objective(
                    &format!("---\nid: {id}\nalias: duplicate\n---\n# Goal\n"),
                    None,
                )
                .unwrap()
            })
            .collect();
            let child = parse_objective(&format!("---\nid: aabbccdd-0000-7000-8000-000000000003\nparent: '{reference}'\n---\n# Child\n"), None).unwrap();
            let child_id = child.id;
            objectives.push(child);
            if reverse {
                objectives.reverse();
            }
            let charter = charter(
                "aabbccdd-0000-7000-8000-000000000004",
                &format!("objectives:\n  - '{reference}'\n"),
            );
            let model = DomainModel {
                charters: vec![charter.clone()],
                objectives,
            };
            assert!(model.objectives_of(&charter).is_empty(), "{reference}");
            let quads = project(&model);
            assert_no_links(&quads, charter.id, &["serves"]);
            assert_no_links(&quads, child_id, &["partOf"]);
        }
    }
}
