use clearhead_core::workspace::calendar::ics::calendar_component_uids;

#[test]
fn observed_event_identity_does_not_require_a_legacy_plan_schedule() {
    // Unknown/custom zones and components without DTSTART still carry UID
    // evidence. VTIMEZONE properties must not count as event identities.
    let source = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nBEGIN:VEVENT\r\nUID:habit-\r\n identity\r\nDTSTART;TZID=ClearHead-UTC+0530:20261109T001500\r\nEND:VEVENT\r\nBEGIN:VTODO\r\nUID:task-identity\r\nEND:VTODO\r\nBEGIN:VTIMEZONE\r\nTZID:ClearHead-UTC+0530\r\nUID:not-an-event\r\nEND:VTIMEZONE\r\nEND:VCALENDAR\r\n";
    assert_eq!(
        calendar_component_uids(source).unwrap(),
        ["habit-identity", "task-identity"]
    );
}
