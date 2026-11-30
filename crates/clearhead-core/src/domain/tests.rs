#[cfg(test)]
mod cases {
    use super::super::*;

    fn charter_with(alias: Option<&str>, parent: Option<&str>) -> Charter {
        Charter {
            id: Uuid::now_v7(),
            title: "Some Title".to_string(),
            alias: alias.map(String::from),
            parent: parent.map(String::from),
            ..Default::default()
        }
    }

    #[test]
    fn omitted_charter_state_is_semantically_new() {
        let mut charter = charter_with(Some("root"), None);
        assert_eq!(charter.state, None, "source omission remains observable");
        assert_eq!(charter.effective_state(), CharterState::New);

        charter.state = Some(CharterState::Active);
        assert_eq!(charter.effective_state(), CharterState::Active);
    }

    #[test]
    fn is_root_when_parent_absent_or_blank() {
        assert!(charter_with(None, None).is_root());
        assert!(charter_with(None, Some("   ")).is_root());
        assert!(!charter_with(None, Some("clearhead-cli")).is_root());
    }

    #[test]
    fn parent_in_matches_alias_case_insensitively() {
        let parent = charter_with(Some("clearhead-cli"), None);
        let child = charter_with(None, Some("CLEARHEAD-CLI"));
        assert_eq!(
            child.parent_in(std::slice::from_ref(&parent)),
            Some(&parent)
        );
    }

    #[test]
    fn parent_in_matches_uuid_at_variable_prefix_lengths() {
        let parent = charter_with(Some("root"), None);
        let hex = parent.id.to_string().replace('-', "");
        // Full, and hex prefixes from the 4-char floor up past 8 (disambiguation).
        for candidate in [
            parent.id.to_string(),
            hex[..4].into(),
            hex[..8].into(),
            hex[..12].into(),
        ] {
            let child = charter_with(None, Some(&format!("#{candidate}")));
            assert_eq!(
                child.parent_in(std::slice::from_ref(&parent)),
                Some(&parent),
                "should match ref #{candidate}"
            );
            assert_eq!(
                charter_with(None, Some(&candidate))
                    .parent_in(std::slice::from_ref(&parent))
                    .is_some(),
                candidate == parent.id.to_string(),
                "frontmatter accepts a bare full UUID, not a bare prefix"
            );
        }
        // Below the floor does not match.
        assert!(
            charter_with(None, Some(&hex[..3]))
                .parent_in(std::slice::from_ref(&parent))
                .is_none()
        );
    }

    #[test]
    fn parent_in_never_matches_title() {
        // Spec: titles are not used for reference resolution.
        let parent = charter_with(Some("root"), None); // title == "Some Title"
        let child = charter_with(None, Some("Some Title"));
        assert!(child.parent_in(std::slice::from_ref(&parent)).is_none());
    }

    #[test]
    fn parent_in_is_none_without_parent() {
        let parent = charter_with(Some("root"), None);
        assert!(
            charter_with(None, None)
                .parent_in(std::slice::from_ref(&parent))
                .is_none()
        );
    }

    #[test]
    fn test_expand_occurrences() {
        use chrono::TimeZone;

        let dt_start = Local.with_ymd_and_hms(2025, 1, 1, 9, 0, 0).unwrap();

        let recurrence = Recurrence {
            frequency: "daily".to_string(),
            interval: Some(1),
            count: Some(3),
            until: None,
            by_second: None,
            by_minute: None,
            by_hour: None,
            by_day: None,
            by_month_day: None,
            by_year_day: None,
            by_week_no: None,
            by_month: None,
            by_set_pos: None,
            week_start: None,
        };

        let plan = Plan {
            id: Uuid::new_v4(),
            name: "Daily Standup".to_string(),
            recurrence: Some(recurrence),
            ..Default::default()
        };

        let occurrences = plan.expand_occurrences(dt_start, 10);

        assert_eq!(occurrences.len(), 3);
        assert_eq!(occurrences[0].format("%Y-%m-%d").to_string(), "2025-01-01");
        assert_eq!(occurrences[1].format("%Y-%m-%d").to_string(), "2025-01-02");
        assert_eq!(occurrences[2].format("%Y-%m-%d").to_string(), "2025-01-03");
    }
}
