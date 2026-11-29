// These invariants round-trip through canonical .actions formatting.
#![cfg(feature = "formatting")]

use chrono::{DateTime, Duration, Local, NaiveDate, TimeZone};
use clearhead_core::domain::time::{Bound, Due, Planned};
use clearhead_core::workspace::actions::lint_document;
use clearhead_core::{
    Action, ActionState, OutputFormat, PredecessorRef, collect_subtree_ids, format, parse_actions,
    parse_document,
};
use proptest::prelude::*;
use proptest::test_runner::FileFailurePersistence;
use std::collections::{HashMap, HashSet};
use uuid::Uuid;
#[path = "support/lifecycle.rs"]
mod lifecycle;

#[derive(Clone, Debug)]
struct ActionSeed {
    depth_key: usize,
    predecessor_key: Option<usize>,
    unresolved_predecessor: Option<String>,
    state: ActionState,
    name: String,
    description: Option<String>,
    priority: Option<u32>,
    contexts: Option<Vec<String>>,
    created_day: u16,
    scheduled_after_creation: Option<u16>,
    duration: Option<u32>,
    due_after_creation: Option<u16>,
    completed_after_creation: Option<u16>,
    charter: Option<String>,
    alias: Option<String>,
    is_sequential: Option<bool>,
}

fn plain_dsl_text() -> impl Strategy<Value = String> {
    let characters = vec![
        'a', 'b', 'Z', '0', ' ', '-', '_', '/', '\\', '$', '!', '*', '+', '@', '%', '^', '#', '>',
        '<', '~', '=', ':', '[', ']', 'é', 'λ',
    ];
    (
        prop::sample::select(vec!['a', 'Z', 'é', 'λ']),
        prop::collection::vec(prop::sample::select(characters), 0..24),
    )
        .prop_map(|(first, rest)| std::iter::once(first).chain(rest).collect())
        .prop_filter(
            "plain text must have normalized boundaries",
            |text: &String| !text.ends_with(char::is_whitespace) && !text.contains("[["),
        )
}

fn malformed_link() -> impl Strategy<Value = String> {
    prop::sample::select(vec![
        "[[]]",
        "[[|target]]",
        "[[label|]]",
        "[[label|target|extra]]",
        "[[target]tail]]",
        "[[bad[link]]",
    ])
    .prop_map(str::to_string)
}

fn dsl_text() -> impl Strategy<Value = String> {
    prop_oneof![
        5 => plain_dsl_text(),
        2 => (plain_dsl_text(), identifier(), plain_dsl_text())
            .prop_map(|(before, target, after)| format!("{before} [[{target}]] {after}")),
        2 => (plain_dsl_text(), identifier(), identifier(), plain_dsl_text())
            .prop_map(|(before, label, target, after)| {
                format!("{before} [[{label}|{target}]] {after}")
            }),
        1 => identifier().prop_map(|target| {
            format!("long-prefix-before-link [[{target}]] after")
        }),
        1 => (plain_dsl_text(), malformed_link(), plain_dsl_text())
            .prop_map(|(before, malformed, after)| format!("{before}{malformed}{after}")),
    ]
}

fn identifier() -> impl Strategy<Value = String> {
    proptest::string::string_regex("[a-z][a-z0-9-]{0,11}").expect("valid identifier regex")
}

// Predecessors name aliases/paths or UUIDs, not action titles. In particular,
// wiki links belong in names/descriptions, not in reference tokens (specification
// reference_syntax.md, Matching Rules).
fn predecessor_reference() -> impl Strategy<Value = String> {
    prop_oneof![
        identifier(),
        prop::collection::vec(identifier(), 2..4).prop_map(|parts| parts.join("/")),
        (
            prop::sample::select(vec!["a", "c"]),
            prop::collection::vec(identifier(), 1..4),
        )
            .prop_map(|(kind, parts)| format!("{kind}:{}", parts.join("/"))),
        any::<u128>().prop_map(|id| format!("#{}", Uuid::from_u128(id))),
        proptest::string::string_regex("#[0-9a-f]{4,32}").expect("valid UUID prefix regex"),
    ]
}

fn action_state() -> impl Strategy<Value = ActionState> {
    prop_oneof![
        Just(ActionState::NotStarted),
        Just(ActionState::InProgress),
        Just(ActionState::BlockedOrAwaiting),
        Just(ActionState::Completed),
        Just(ActionState::Cancelled),
    ]
}

fn action_seed() -> impl Strategy<Value = ActionSeed> {
    (
        (
            any::<usize>(),
            any::<Option<usize>>(),
            prop::option::of(predecessor_reference()),
            action_state(),
            dsl_text(),
            prop::option::of(dsl_text()),
            prop::option::of(1u32..=9),
            prop::option::of(prop::collection::vec(identifier(), 1..4)),
        ),
        (
            0u16..=3_000,
            prop::option::of(0u16..=30),
            prop::option::of(1u32..=1_440),
            prop::option::of(0u16..=60),
            prop::option::of(0u16..=60),
            prop::option::of(dsl_text()),
            prop::option::of(identifier()),
            any::<bool>(),
        ),
    )
        .prop_map(
            |(
                (
                    depth_key,
                    predecessor_key,
                    unresolved_predecessor,
                    state,
                    name,
                    description,
                    priority,
                    contexts,
                ),
                (
                    created_day,
                    scheduled_after_creation,
                    duration,
                    due_after_creation,
                    completed_after_creation,
                    charter,
                    alias,
                    sequential,
                ),
            )| ActionSeed {
                depth_key,
                predecessor_key,
                unresolved_predecessor,
                state,
                name,
                description,
                priority,
                contexts,
                created_day,
                scheduled_after_creation,
                duration: scheduled_after_creation.and(duration),
                due_after_creation,
                completed_after_creation: matches!(
                    state,
                    ActionState::Completed | ActionState::Cancelled
                )
                .then_some(completed_after_creation.unwrap_or_default()),
                charter,
                alias,
                is_sequential: sequential.then_some(true),
            },
        )
}

fn generated_actions() -> impl Strategy<Value = Vec<Action>> {
    (any::<u64>(), prop::collection::vec(action_seed(), 1..10)).prop_map(|(salt, seeds)| {
        let ids: Vec<_> = (0..seeds.len())
            .map(|index| Uuid::from_u128((u128::from(salt) << 64) | (index as u128 + 1)))
            .collect();
        let mut ancestors = Vec::new();
        let mut actions = Vec::with_capacity(seeds.len());
        for (index, seed) in seeds.into_iter().enumerate() {
            let max_depth = ancestors.len().min(5);
            let depth = if index == 0 {
                0
            } else {
                seed.depth_key % (max_depth + 1)
            };
            let parent_id = depth
                .checked_sub(1)
                .map(|parent_depth| ancestors[parent_depth]);
            ancestors.truncate(depth);
            ancestors.push(ids[index]);

            let mut predecessors = Vec::new();
            if index > 0
                && let Some(key) = seed.predecessor_key
            {
                let id = ids[key % index];
                predecessors.push(PredecessorRef {
                    raw_ref: format!("#{id}"),
                    resolved_uuid: Some(id),
                });
            }
            if let Some(raw_ref) = seed.unresolved_predecessor {
                predecessors.push(PredecessorRef {
                    resolved_uuid: raw_ref
                        .strip_prefix('#')
                        .and_then(|value| Uuid::parse_str(value).ok()),
                    raw_ref,
                });
            }
            let created_at = generated_datetime(seed.created_day, 0);
            actions.push(Action {
                recurrence_rule: None,
                id: ids[index],
                parent_id,
                state: seed.state,
                name: seed.name,
                description: seed.description,
                priority: seed.priority,
                contexts: seed.contexts,
                planned: seed.scheduled_after_creation.map(|days| {
                    let start = Bound::minute(generated_datetime(seed.created_day, days));
                    match seed.duration {
                        Some(minutes) => Planned::from_minutes(start, minutes),
                        None => Planned::at(start),
                    }
                }),
                due_date: seed
                    .due_after_creation
                    .map(|days| Due::by(Bound::minute(generated_datetime(seed.created_day, days)))),
                completed_at: seed
                    .completed_after_creation
                    .map(|days| Bound::minute(generated_datetime(seed.created_day, days))),
                created_at: Some(Bound::minute(created_at)),
                predecessors: (!predecessors.is_empty()).then_some(predecessors),
                charter: seed.charter,
                alias: seed.alias,
                is_sequential: seed.is_sequential,
                plan_id: None,
                external_occurrence_key: None,
                native_occurrence: None,
            });
        }
        actions
    })
}

fn generated_datetime(created_day: u16, days_after_creation: u16) -> DateTime<Local> {
    let date = NaiveDate::from_ymd_opt(2020, 1, 1).expect("fixed date is valid")
        + Duration::days(i64::from(created_day + days_after_creation));
    Local
        .from_local_datetime(
            &date
                .and_hms_opt(12, 0, 0)
                .expect("midday is always a valid naive time"),
        )
        .single()
        .expect("local midday is unambiguous")
}

fn property_config() -> ProptestConfig {
    let mut config = ProptestConfig::with_failure_persistence(FileFailurePersistence::Direct(
        "tests/generated_invariants.proptest-regressions",
    ));
    config.cases = 256;
    config
}

fn reachable_ids(actions: &[Action], root_id: Uuid) -> HashSet<Uuid> {
    let mut reachable = HashSet::from([root_id]);
    loop {
        let before = reachable.len();
        for action in actions {
            if action.parent_id.is_some_and(|id| reachable.contains(&id)) {
                reachable.insert(action.id);
            }
        }
        if reachable.len() == before {
            return reachable;
        }
    }
}

#[test]
fn wiki_links_with_valid_predecessors_round_trip() {
    // The saved failure used `aaaaaaaa [[a|a]] a` as a predecessor. Keep the
    // hex reference, but put linked prose in the fields that admit it.
    for raw_ref in [
        "aaaaaaaa",
        "missing",
        "home/missing",
        "a:home/missing",
        "c:home/missing",
        "#aaaaaaaa",
        "#00000000000000000000000000000002",
        "#00000000-0000-0000-0000-000000000002",
        "00000000000000000000000000000002",
        "00000000-0000-0000-0000-000000000002",
    ] {
        let actions = vec![Action {
            id: Uuid::from_u128(1),
            name: "aaaaaaaa [[a|a]] a".to_string(),
            description: Some(r"budget $5; [[a]] literal [brackets] and \path".to_string()),
            predecessors: Some(vec![PredecessorRef {
                raw_ref: raw_ref.to_string(),
                resolved_uuid: raw_ref
                    .strip_prefix('#')
                    .and_then(|value| Uuid::parse_str(value).ok()),
            }]),
            ..Action::default()
        }];
        let once = format(&actions, OutputFormat::Actions, None, None).unwrap();
        let reparsed = parse_actions(&once).unwrap();
        assert_eq!(reparsed, actions, "reference {raw_ref:?}");
        assert_eq!(
            format(&reparsed, OutputFormat::Actions, None, None).unwrap(),
            once,
            "reference {raw_ref:?}"
        );
    }
}

proptest! {
    #![proptest_config(property_config())]

    #[test]
    fn generated_predecessors_are_references_not_prose(actions in generated_actions()) {
        // Independently check the supported reference shapes, including resolved
        // predecessors, so switching back to dsl_text() cannot pass unnoticed.
        let reference = regex::Regex::new(concat!(
            r"\A(?:",
            r"(?:[ac]:)?[a-z][a-z0-9-]*(?:/[a-z][a-z0-9-]*)*",
            r"|#[0-9a-f]{4,32}",
            r"|#[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}",
            r")\z",
        )).unwrap();
        for action in actions {
            for predecessor in action.predecessors.into_iter().flatten() {
                prop_assert!(reference.is_match(&predecessor.raw_ref), "{:?}", predecessor.raw_ref);
            }
        }
    }

    #[test]
    fn actions_round_trip_preserves_generated_semantics(actions in generated_actions()) {
        let rendered = format(
            &actions,
            OutputFormat::Actions,
            None,
            None,
        ).expect("generated valid actions should format");
        let reparsed = parse_actions(&rendered)
            .unwrap_or_else(|error| panic!("formatted generated actions should parse strictly: {error}\n{rendered}"));

        prop_assert_eq!(reparsed, actions);
    }

    #[test]
    fn valid_links_survive_at_generated_offsets(
        prefix in proptest::string::string_regex("[a-z]{20,30}").expect("valid prefix regex"),
        target in proptest::string::string_regex("[a-z]{1,5}").expect("valid target regex"),
        suffix in proptest::string::string_regex("[a-z]{1,8}").expect("valid suffix regex"),
    ) {
        let expected_name = format!("{prefix} [[{target}]] {suffix}");
        let action = Action {
            id: Uuid::from_u128(1),
            name: expected_name.clone(),
            ..Action::default()
        };

        let rendered = format(&vec![action], OutputFormat::Actions, None, None)
            .expect("generated linked action should format");
        let reparsed = parse_actions(&rendered)
            .expect("formatted linked action should parse strictly");

        let rendered_link = format!("[[{target}]]");
        prop_assert!(rendered.contains(&rendered_link));
        prop_assert_eq!(&reparsed[0].name, &expected_name);
    }

    #[test]
    fn malformed_link_shapes_round_trip_as_literal_text(
        malformed in malformed_link(),
        prefix in proptest::string::string_regex("[a-z]{1,12}").expect("valid prefix regex"),
    ) {
        let expected_name = format!("{prefix}{malformed}suffix");
        let action = Action {
            id: Uuid::from_u128(1),
            name: expected_name.clone(),
            ..Action::default()
        };

        let rendered = format(&vec![action], OutputFormat::Actions, None, None)
            .expect("generated malformed-link prose should format as literals");
        let reparsed = parse_actions(&rendered)
            .expect("escaped malformed-link prose should parse strictly");

        prop_assert!(!rendered.contains(&malformed));
        prop_assert_eq!(&reparsed[0].name, &expected_name);
    }

    #[test]
    fn formatting_generated_actions_is_idempotent(actions in generated_actions()) {
        let once = format(&actions, OutputFormat::Actions, None, None)
            .expect("generated valid actions should format");
        let reparsed = parse_actions(&once)
            .unwrap_or_else(|error| panic!("formatted generated actions should parse strictly: {error}\n{once}"));
        let twice = format(&reparsed, OutputFormat::Actions, None, None)
            .expect("reparsed actions should format");

        prop_assert_eq!(twice, once);
    }

    #[test]
    fn tree_consistency_codes_follow_planted_closedness(
        parent_closed in any::<bool>(),
        child_closed in any::<bool>(),
        cancelled in any::<bool>(),
    ) {
        let closed_state = if cancelled {
            ActionState::Cancelled
        } else {
            ActionState::Completed
        };
        let parent_id = Uuid::from_u128(1);
        let completed_at = generated_datetime(4_000, 0);
        let actions = vec![
            Action {
                id: parent_id,
                name: "parent".to_string(),
                state: if parent_closed { closed_state } else { ActionState::NotStarted },
                completed_at: parent_closed.then_some(Bound::minute(completed_at)),
                ..Action::default()
            },
            Action {
                id: Uuid::from_u128(2),
                parent_id: Some(parent_id),
                name: "child".to_string(),
                state: if child_closed { closed_state } else { ActionState::NotStarted },
                completed_at: child_closed.then_some(Bound::minute(completed_at)),
                ..Action::default()
            },
        ];
        let rendered = format(&actions, OutputFormat::Actions, None, None)
            .expect("planted tree should format");
        let document = parse_document(&rendered).expect("planted tree should parse");
        let codes: HashSet<_> = lint_document(&document)
            .into_iter()
            .map(|diagnostic| diagnostic.code)
            .collect();

        prop_assert_eq!(codes.contains("W002"), parent_closed && !child_closed);
        prop_assert_eq!(codes.contains("W003"), !parent_closed && child_closed);
    }

    #[test]
    fn closing_a_generated_subtree_is_local_and_complete(
        actions in generated_actions(),
        root_key in any::<usize>(),
        cancelled in any::<bool>(),
    ) {
        let root = &actions[root_key % actions.len()];
        let expected_ids = reachable_ids(&actions, root.id);
        let original_actions = actions.clone();
        let original_by_id: HashMap<_, _> = actions
            .iter()
            .map(|action| (action.id, action.clone()))
            .collect();
        let closing_state = if cancelled {
            ActionState::Cancelled
        } else {
            ActionState::Completed
        };
        let closed_at = generated_datetime(4_000, 0);

        let after = lifecycle::cascade(&actions, root.id, closing_state, closed_at);
        for action in after.iter().filter(|a| !expected_ids.contains(&a.id)) {
            prop_assert_eq!(action, &original_by_id[&action.id]);
        }
        let closed: Vec<_> = after.into_iter().filter(|a| expected_ids.contains(&a.id)).collect();
        let actual_ids: HashSet<_> = closed.iter().map(|action| action.id).collect();
        let expected_order: Vec<_> = actions
            .iter()
            .filter(|action| expected_ids.contains(&action.id))
            .map(|action| action.id)
            .collect();
        let actual_order: Vec<_> = closed.iter().map(|action| action.id).collect();

        prop_assert_eq!(&actual_ids, &expected_ids);
        prop_assert_eq!(actual_order, expected_order);
        prop_assert_eq!(collect_subtree_ids(&actions, root.id).into_iter().collect::<HashSet<_>>(), expected_ids);
        prop_assert_eq!(&actions, &original_actions, "source order and values must remain unchanged");

        for action in &closed {
            let original = &original_by_id[&action.id];
            let preserve_history = original.state.is_terminal()
                && (action.id != root.id || original.state == closing_state);
            let expected_state = if preserve_history { original.state } else { closing_state };
            let expected_completed_at = if preserve_history {
                original.completed_at
            } else {
                Some(Bound::minute(closed_at))
            };
            prop_assert_eq!(action.state, expected_state);
            prop_assert_eq!(action.completed_at, expected_completed_at);
            prop_assert_eq!(action.parent_id, original.parent_id);
            let mut expected = original.clone();
            expected.state = expected_state;
            expected.completed_at = expected_completed_at;
            prop_assert_eq!(action, &expected);
        }
    }
}
