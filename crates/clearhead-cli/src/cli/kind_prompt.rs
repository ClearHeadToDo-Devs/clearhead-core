//! Kind-change proposals as text, and the terminal prompt that answers them
//! (platform Decision 56, amended 2026-12-14): in a terminal, sync asks
//! accept, revert or defer for each proposal no flag answered.

use std::fmt::Write as _;
use std::io::{self, BufRead, Write};

use clearhead_core::ActionState;
use clearhead_core::workspace::calendar::kind_change::{
    KindAnswer, KindAnswers, KindChange, KindDirection,
};

/// A proposal with the effects `process.md` asks a person to review.
pub(crate) fn render(change: &KindChange) -> String {
    let list = |items: &[(uuid::Uuid, String)]| {
        if items.is_empty() {
            "none".to_owned()
        } else {
            items
                .iter()
                .map(|(id, name)| format!("{name} #{id}"))
                .collect::<Vec<_>>()
                .join(", ")
        }
    };
    let mut text = String::new();
    let mut line = |line: String| {
        text.push_str(&line);
        text.push('\n');
    };
    line(format!(
        "kind change proposed, {}: {} #{} at {}",
        change.direction, change.name, change.id, change.location
    ));
    line(format!("  resulting block: {}", change.block));
    match change.direction {
        KindDirection::OneOffToRecurring => {
            line("  becomes a Habit with the same id; its first occurrence gets its own id".into());
            line(format!(
                "  children (become its template): {}",
                list(&change.children)
            ));
            line(format!(
                "  waiting on it (will wait on its first occurrence): {}",
                list(&change.waiting)
            ));
        }
        KindDirection::RecurringToOneOff => {
            line(match change.open_occurrences.split_last() {
                Some((newest, older)) => format!(
                    "  completes the Habit; open occurrence #{newest} ({}) becomes the one-off Action at {}, {} older open occurrence(s) stay open",
                    change.occurrence_block.as_deref().unwrap_or("no block"),
                    change.block,
                    older.len()
                ),
                None => format!(
                    "  ends the Habit; with no open occurrence, it becomes the one-off Action, keeping #{} and its template steps as children",
                    change.id
                ),
            });
            line(format!("  template steps: {}", list(&change.children)));
            line(format!("  waiting on it: {}", list(&change.waiting)));
        }
    }
    let contexts = if change.contexts.is_empty() {
        "none".to_owned()
    } else {
        change
            .contexts
            .iter()
            .map(|c| format!("+{c}"))
            .collect::<Vec<_>>()
            .join(" ")
    };
    let mut last = String::new();
    let _ = write!(
        last,
        "  state {}, priority {}, contexts {contexts}",
        state_word(change.state),
        change
            .priority
            .map_or_else(|| "none".to_owned(), |p| p.to_string())
    );
    line(last);
    text
}

/// A deferred proposal in the sync report: in full, or as one line when the
/// prompt has already shown it.
pub(crate) fn render_deferred(change: &KindChange, shown: bool) -> String {
    if shown {
        format!("kind change deferred: {} #{}\n", change.name, change.id)
    } else {
        render(change)
    }
}

fn state_word(state: ActionState) -> &'static str {
    use ActionState::*;
    match state {
        NotStarted => "not started",
        InProgress => "in progress",
        Completed => "completed",
        BlockedOrAwaiting => "blocked",
        Cancelled => "cancelled",
    }
}

/// Print each proposal with its effects and ask for its answer, adding the
/// accepted and reverted ones to `answers`. A deferred proposal changes
/// nothing, and the next sync asks again.
pub(crate) fn ask(
    input: &mut impl BufRead,
    output: &mut impl Write,
    proposals: &[KindChange],
    answers: &mut KindAnswers,
) -> io::Result<()> {
    for change in proposals {
        write!(output, "{}", render(change))?;
        let reference = format!("#{}", change.id);
        match ask_one(input, output)? {
            Some(KindAnswer::Accept) => answers.accept.push(reference),
            Some(KindAnswer::Revert) => answers.revert.push(reference),
            None => {}
        }
    }
    Ok(())
}

/// One answer: `a`, `r` or `d` (or the word). A blank line or the end of
/// input defers; anything else asks again.
fn ask_one(input: &mut impl BufRead, output: &mut impl Write) -> io::Result<Option<KindAnswer>> {
    loop {
        write!(output, "accept, revert or defer? [a/r/D] ")?;
        output.flush()?;
        let mut line = String::new();
        if input.read_line(&mut line)? == 0 {
            writeln!(output)?;
            return Ok(None);
        }
        match line.trim().to_ascii_lowercase().as_str() {
            "a" | "accept" => return Ok(Some(KindAnswer::Accept)),
            "r" | "revert" => return Ok(Some(KindAnswer::Revert)),
            "" | "d" | "defer" => return Ok(None),
            other => writeln!(
                output,
                "'{other}' is not an answer: type a to accept, r to revert or d to defer"
            )?,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use clearhead_core::workspace::resource::{ResourceLocation, WorkspacePath};

    fn proposal(id: &str) -> KindChange {
        KindChange {
            id: id.parse().unwrap(),
            alias: None,
            name: "Review".into(),
            direction: KindDirection::RecurringToOneOff,
            location: ResourceLocation::workspace(
                WorkspacePath::new(format!(
                    "plans/01951111-0000-7000-8000-0000000000f0/{id}.ics"
                ))
                .unwrap(),
            ),
            block: "@2026-11-09T09:00Z/2026-11-09T10:00Z".into(),
            state: ActionState::NotStarted,
            priority: None,
            contexts: Vec::new(),
            children: Vec::new(),
            waiting: Vec::new(),
            open_occurrences: Vec::new(),
            occurrence_block: None,
        }
    }

    const FIRST: &str = "01951111-0000-7000-8000-000000000091";
    const SECOND: &str = "01951111-0000-7000-8000-000000000092";

    /// Answer the two proposals with `typed`; the answers and what was shown.
    fn answer(typed: &str) -> (KindAnswers, String) {
        let mut answers = KindAnswers::default();
        let mut shown = Vec::new();
        ask(
            &mut typed.as_bytes(),
            &mut shown,
            &[proposal(FIRST), proposal(SECOND)],
            &mut answers,
        )
        .unwrap();
        (answers, String::from_utf8(shown).unwrap())
    }

    #[test]
    fn each_proposal_is_shown_with_its_effects_before_its_question() {
        let (_, shown) = answer("d\nd\n");
        let first = shown.find(&format!("Review #{FIRST}")).unwrap();
        let question = shown.find("accept, revert or defer?").unwrap();
        let second = shown.find(&format!("Review #{SECOND}")).unwrap();
        assert!(first < question && question < second, "{shown}");
        assert!(
            shown.contains("resulting block: @2026-11-09T09:00Z"),
            "{shown}"
        );
    }

    #[test]
    fn accept_and_revert_answer_their_proposals() {
        let (answers, _) = answer("a\nrevert\n");
        assert_eq!(answers.accept, vec![format!("#{FIRST}")]);
        assert_eq!(answers.revert, vec![format!("#{SECOND}")]);
        assert!(!answers.accept_all);
    }

    #[test]
    fn defer_and_a_blank_line_leave_proposals_unanswered() {
        let (answers, _) = answer("D\n\n");
        assert_eq!(answers, KindAnswers::default());
    }

    #[test]
    fn an_invalid_answer_asks_again() {
        let (answers, shown) = answer("yes\naccept\nr\n");
        assert_eq!(answers.accept, vec![format!("#{FIRST}")]);
        assert_eq!(answers.revert, vec![format!("#{SECOND}")]);
        assert!(shown.contains("'yes' is not an answer"), "{shown}");
        assert_eq!(shown.matches("accept, revert or defer?").count(), 3);
    }

    #[test]
    fn a_proposal_deferred_at_the_prompt_is_listed_not_shown_again() {
        let change = proposal(FIRST);
        let listed = render_deferred(&change, true);
        assert_eq!(listed, format!("kind change deferred: Review #{FIRST}\n"));
        assert_eq!(render_deferred(&change, false), render(&change));
    }

    #[test]
    fn the_end_of_input_defers_the_rest() {
        let (answers, _) = answer("a\n");
        assert_eq!(answers.accept, vec![format!("#{FIRST}")]);
        assert!(answers.revert.is_empty());
    }
}
