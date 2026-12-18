//! Calendar conflicts in the terminal (=conflict-choices): in a terminal, sync
//! shows each conflict no flag settled, with both values, and asks which side
//! wins. Without a terminal it never asks; doctor --json gives the same
//! decisions to scripts.

use std::io::{self, BufRead, Write};

use clearhead_core::workspace::calendar::undecided::CalendarDecision;
use clearhead_core::{SyncConflictChoice, SyncConflictResolution};

/// A conflict as the prompt shows it: the item, then one line per field.
fn render(decision: &CalendarDecision) -> String {
    let mut text = format!("conflict: {} #{}\n", decision.name, decision.id);
    for field in &decision.fields {
        text.push_str(&format!("  {}\n", field.shown));
    }
    text
}

/// Show each conflict and ask for its side, adding a choice scoped to it for
/// each one answered. A deferred conflict stays as it is, and the next sync
/// asks again.
pub(crate) fn ask(
    input: &mut impl BufRead,
    output: &mut impl Write,
    decisions: &[CalendarDecision],
    choices: &mut Vec<SyncConflictChoice>,
) -> io::Result<()> {
    for decision in decisions {
        write!(output, "{}", render(decision))?;
        if let Some(prefer) = ask_one(input, output)? {
            choices.push(SyncConflictChoice {
                prefer,
                action: Some(format!("#{}", decision.id)),
            });
        }
    }
    Ok(())
}

/// One answer: `h`, `c` or `d` (or the word). A blank line or the end of
/// input defers; anything else asks again.
fn ask_one(
    input: &mut impl BufRead,
    output: &mut impl Write,
) -> io::Result<Option<SyncConflictResolution>> {
    loop {
        write!(output, "keep here, take the calendar's, or defer? [h/c/D] ")?;
        output.flush()?;
        let mut line = String::new();
        if input.read_line(&mut line)? == 0 {
            writeln!(output)?;
            return Ok(None);
        }
        match line.trim().to_ascii_lowercase().as_str() {
            "h" | "here" => return Ok(Some(SyncConflictResolution::PreferAction)),
            "c" | "calendar" => return Ok(Some(SyncConflictResolution::PreferCalendar)),
            "" | "d" | "defer" => return Ok(None),
            other => writeln!(
                output,
                "'{other}' is not an answer: type h to keep the values here, c to take the calendar's or d to defer"
            )?,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use clearhead_core::workspace::calendar::undecided::Disagreement;
    use serde_json::json;

    const FIRST: &str = "01951111-0000-7000-8000-0000000000a1";
    const SECOND: &str = "01951111-0000-7000-8000-0000000000a2";

    fn decision(id: &str, name: &str) -> CalendarDecision {
        CalendarDecision {
            id: id.parse().unwrap(),
            name: name.into(),
            fields: vec![Disagreement {
                field: "priority",
                here: json!(3),
                calendar: json!(1),
                shown: "priority: 3 here, 1 on the calendar".into(),
            }],
            choices: Vec::new(),
        }
    }

    /// Answer the two conflicts with `typed`; the choices and what was shown.
    fn answer(typed: &str) -> (Vec<SyncConflictChoice>, String) {
        let mut choices = Vec::new();
        let mut shown = Vec::new();
        ask(
            &mut typed.as_bytes(),
            &mut shown,
            &[decision(FIRST, "Buy soap"), decision(SECOND, "Buy milk")],
            &mut choices,
        )
        .unwrap();
        (choices, String::from_utf8(shown).unwrap())
    }

    fn scoped(prefer: SyncConflictResolution, id: &str) -> SyncConflictChoice {
        SyncConflictChoice {
            prefer,
            action: Some(format!("#{id}")),
        }
    }

    #[test]
    fn each_conflict_is_shown_with_both_values_before_its_question() {
        let (_, shown) = answer("d\nd\n");
        let first = shown.find(&format!("Buy soap #{FIRST}")).unwrap();
        let values = shown.find("priority: 3 here, 1 on the calendar").unwrap();
        let question = shown
            .find("keep here, take the calendar's, or defer?")
            .unwrap();
        let second = shown.find(&format!("Buy milk #{SECOND}")).unwrap();
        assert!(
            first < values && values < question && question < second,
            "{shown}"
        );
    }

    #[test]
    fn here_and_calendar_choose_a_side_for_their_conflict_only() {
        let (choices, _) = answer("h\ncalendar\n");
        assert_eq!(
            choices,
            vec![
                scoped(SyncConflictResolution::PreferAction, FIRST),
                scoped(SyncConflictResolution::PreferCalendar, SECOND),
            ]
        );
    }

    #[test]
    fn defer_and_a_blank_line_leave_conflicts_as_they_are() {
        let (choices, _) = answer("D\n\n");
        assert!(choices.is_empty());
    }

    #[test]
    fn an_invalid_answer_asks_again() {
        let (choices, shown) = answer("yes\nc\nd\n");
        assert_eq!(
            choices,
            vec![scoped(SyncConflictResolution::PreferCalendar, FIRST)]
        );
        assert!(shown.contains("'yes' is not an answer"), "{shown}");
        assert_eq!(shown.matches("or defer? [h/c/D]").count(), 3);
    }

    #[test]
    fn the_end_of_input_defers_the_rest() {
        let (choices, _) = answer("h\n");
        assert_eq!(
            choices,
            vec![scoped(SyncConflictResolution::PreferAction, FIRST)]
        );
    }
}
