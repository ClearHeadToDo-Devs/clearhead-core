mod common;
use clearhead_cli::get_action_list_struct;
use common::get_examples;

#[test]
fn test_snapshots_from_specification_examples() {
    for (example_name, content) in get_examples() {
        // Parse the content into our ActionList struct
        let mut actions = get_action_list_struct(&content)
            .unwrap_or_else(|_| panic!("Failed to parse example: {}", example_name));

        // This fixture exercises resolution as well as parsing: short UUIDs
        // need the complete candidate set, unlike a full UUID read by the codec.
        if example_name == "with_short_uuid" {
            let model = clearhead_core::DomainModel {
                charters: vec![clearhead_core::Charter {
                    actions: actions.clone(),
                    ..Default::default()
                }],
                ..Default::default()
            };
            for predecessor in actions
                .iter_mut()
                .flat_map(|a| a.predecessors.iter_mut().flatten())
            {
                let target = clearhead_core::resolve_reference(
                    &model,
                    &predecessor.raw_ref,
                    &clearhead_core::ReferenceOptions::default(),
                )
                .expect("UUID-sigil fixture references must resolve");
                let clearhead_core::ReferenceTarget::Action(id) = target else {
                    panic!("fixture predecessor must resolve to an action");
                };
                predecessor.resolved_uuid = Some(id);
            }
        }

        // Use insta to assert against a RON snapshot
        insta::with_settings!({
            sort_maps => true,
            // Naive DSL timestamps intentionally use the machine's local zone.
            // Preserve the date/time assertion while making snapshots portable
            // across developer and CI timezone offsets.
            filters => vec![(r"(T\d{2}:\d{2}:\d{2})(?:Z|[+-]\d{2}:\d{2})", "$1[local-offset]")],
        }, {
            insta::assert_ron_snapshot!(example_name, actions, {
                "[].id" => "[uuid]",
                "[].parent_id" => "[uuid]",
                "[].predecessors[].resolved_uuid" => "[uuid]",
                "[].predecessors[].raw_ref" => "[predecessor_ref]"
            });
        });
    }
}
