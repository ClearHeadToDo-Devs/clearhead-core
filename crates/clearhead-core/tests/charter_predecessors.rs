// charters.md: a charter's own `predecessors` order the charter, not the actions it holds.
use clearhead_core::{
    Charter, DomainModel,
    rdf::{self, app},
    workspace::charter::{format_charter, parse_charter},
};
use oxrdf::{NamedNode, Quad};
use uuid::Uuid;

fn charter(id: Uuid, fields: &str) -> Charter {
    parse_charter(&format!("---\nid: {id}\n{fields}---\n# Charter\n"))
        .unwrap()
        .into_charter(id)
}

fn has(quads: &[Quad], subject: Uuid, predicate: &str, object: Uuid) -> bool {
    quads.contains(&Quad::new(
        NamedNode::new(format!("urn:uuid:{subject}")).unwrap(),
        NamedNode::new(format!("{}{predicate}", app::APP_NS)).unwrap(),
        NamedNode::new(format!("urn:uuid:{object}")).unwrap(),
        rdf::transient_graph_name(),
    ))
}

#[test]
fn charter_predecessors_are_after_and_waits_on_the_charter_only() {
    let (id, wait) = (Uuid::from_u128(1), Uuid::from_u128(2));
    let mut held = charter(id, &format!("predecessors: [{wait}]\n"));
    held.actions.push(clearhead_core::Action {
        id: Uuid::from_u128(3),
        name: "Held".into(),
        ..Default::default()
    });
    let model = DomainModel {
        objectives: vec![],
        charters: vec![held],
    };
    let quads = app::project_app(
        &model,
        &app::Locations::default(),
        None,
        &chrono::Utc,
        rdf::transient_graph_name(),
    )
    .unwrap();
    assert!(has(&quads, id, "after", wait));
    assert!(has(&quads, id, "waitsOn", wait));
    assert!(!has(&quads, Uuid::from_u128(3), "waitsOn", wait));
}

#[test]
fn a_rewrite_of_the_charter_keeps_its_predecessors() {
    let wait = Uuid::from_u128(2);
    let source = format!(
        "---\nid: {}\npredecessors:\n  - c:venue\n  - {wait}\n---\n# Party\n",
        Uuid::from_u128(1)
    );
    let written = format_charter(&parse_charter(&source).unwrap().into_charter(Uuid::nil()));
    assert!(written.contains(&format!("predecessors:\n  - c:venue\n  - {wait}\n")));
}
