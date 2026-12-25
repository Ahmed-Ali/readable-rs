// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

use readable_rs::{ExtractOptions, diagnostics::*, extract, extract_with_diagnostics};

const URL: &str = "https://example.org/";
const TEXT: &str = "The results from the first experiment are recorded in this chapter. ";

#[test]
fn diagnostics_are_owned_bounded_and_do_not_change_the_output() {
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<ExtractionDiagnostics>();
    let html = format!(
        "<main><section id='one'><h2>A</h2><p>{0}</p></section>{1}<section id='two'><h2>B</h2><p>{0}</p></section></main>",
        TEXT.repeat(6),
        "<div class='ad'>Buy</div>".repeat(21)
    );
    let expected = extract(&html, URL, ExtractOptions::default());
    let (page, report) = extract_with_diagnostics(&html, URL, ExtractOptions::default());
    assert_eq!(
        expected.content.unwrap().to_string(),
        page.content.unwrap().to_string()
    );
    assert_eq!(report.selected_attempt, Some(0));
    assert_eq!(report.confidence(), Confidence::High);
    let attempt = &report.attempts[0];
    assert!(attempt.joined_sections);
    assert!(attempt.candidates[0].score.is_some());
    assert_eq!(attempt.selected.as_ref().unwrap().tag, "main");
    assert_eq!(attempt.rejected_count, 21);
    assert_eq!(attempt.rejected.len(), 16);
    assert!(
        attempt
            .rejected
            .iter()
            .all(|(_, r)| *r == Rejection::Interruption)
    );
}

#[test]
fn short_results_tie_and_the_first_pass_wins() {
    let (_, report) = extract_with_diagnostics(
        &format!("<article><p>{TEXT}</p></article>"),
        URL,
        ExtractOptions::default(),
    );
    assert_eq!(report.selected_attempt, Some(0));
    assert_eq!(report.attempts.len(), 4);
    assert!(
        report
            .attempts
            .iter()
            .all(|a| a.outcome == AttemptOutcome::BelowThreshold)
    );
    assert!(!report.attempts[1].strip_unlikelys);
    assert!(!report.attempts[2].weight_classes);
    assert!(!report.attempts[3].clean_conditionally);
    assert_eq!(report.confidence(), Confidence::Medium);
}

#[test]
fn identify_scoring_limit_and_retain_previous_winner() {
    let (page, report) = extract_with_diagnostics(
        &format!("<article><p>{TEXT}</p><div class='comments'><p>{TEXT}</p></div></article>"),
        URL,
        ExtractOptions {
            max_elements_to_parse: 1,
            ..Default::default()
        },
    );
    assert!(page.content.is_some());
    assert_eq!(report.selected_attempt, Some(0));
    assert_eq!(report.attempts.len(), 2);
    assert_eq!(report.attempts[1].outcome, AttemptOutcome::ScoringLimit);
    assert!(report.attempts[1].candidates.is_empty());
    let (_, empty) =
        extract_with_diagnostics("<body hidden></body>", URL, ExtractOptions::default());
    assert_eq!(empty.confidence(), Confidence::None);
    assert_eq!(empty.attempts[0].outcome, AttemptOutcome::Empty);
}
