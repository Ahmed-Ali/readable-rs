// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

//! Optional, owned extraction diagnostics. No DOM references or article text.
use crate::{ExtractOptions, NodeExt, NodeScoreStore, parser::NodeRef};

/// The evidence supporting the selected result. This is a heuristic, not a probability.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Confidence {
    /// No meaningful result.
    #[default]
    None,
    /// The whole body was used or only media survived.
    Low,
    /// A scored candidate was short or required a relaxed pass.
    Medium,
    /// A scored first pass reached the requested threshold.
    High,
}

/// What happened on a single pass.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum AttemptOutcome {
    /// No usable text or media survived.
    #[default]
    Empty,
    /// The scoring limit stopped extraction before scoring.
    ScoringLimit,
    /// Meaningful output fell short of the requested threshold.
    BelowThreshold,
    /// Meaningful output reached the requested threshold.
    Accepted,
}

/// An element considered by the scorer or during sibling assembly.
#[derive(Clone, Debug)]
pub struct Candidate {
    /// HTML element name.
    pub tag: String,
    /// The first 80 characters of its HTML id, when present.
    pub id: Option<String>,
    /// Link-density-adjusted score, if the element was scored.
    pub score: Option<f64>,
}

impl Candidate {
    pub(crate) fn new(node: &NodeRef, scores: &NodeScoreStore) -> Self {
        Self {
            tag: node
                .element_name()
                .unwrap_or_default()
                .chars()
                .take(80)
                .collect(),
            id: node.attr_value("id").map(|s| s.chars().take(80).collect()),
            score: scores.readability_score(node),
        }
    }
}

/// Why a sibling was excluded during assembly.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Rejection {
    /// Outside the selected group of sections.
    Boundary,
    /// An ad or signup interruption.
    Interruption,
    /// No in-scope link to the note.
    UnlinkedNote,
    /// Insufficient supporting content or score.
    WeakSibling,
}

/// Summary of a single attempt, before final URL rewriting and normalization.
#[derive(Clone, Debug, Default)]
pub struct ExtractionAttempt {
    /// Whether unlikely candidates were stripped.
    pub strip_unlikelys: bool,
    /// Whether classes and IDs influenced scores.
    pub weight_classes: bool,
    /// Whether conditional cleanup ran.
    pub clean_conditionally: bool,
    /// Number of elements submitted for scoring, including over-limit passes.
    pub scoring_elements: usize,
    /// Up to 16 leading candidates in descending order, before ancestor promotion.
    pub candidates: Vec<Candidate>,
    /// Final container after any ancestor promotion or section grouping.
    pub selected: Option<Candidate>,
    /// Whether scoring fell back to wrapping the body.
    pub body_fallback: bool,
    /// Whether related sections were grouped.
    pub joined_sections: bool,
    /// Total exclusions during sibling and section assembly.
    pub rejected_count: usize,
    /// First 16 exclusions. Earlier DOM cleanup is outside this sample.
    pub rejected: Vec<(Candidate, Rejection)>,
    /// Length used for retry decisions, in Unicode scalar values.
    pub characters: usize,
    /// Result of this attempt.
    pub outcome: AttemptOutcome,
}

impl ExtractionAttempt {
    pub(crate) fn new(options: &ExtractOptions) -> Self {
        Self {
            strip_unlikelys: options.strip_unlikelys,
            weight_classes: options.weight_classes,
            clean_conditionally: options.clean_conditionally,
            ..Self::default()
        }
    }
    pub(crate) fn reject(&mut self, node: &NodeRef, store: &NodeScoreStore, why: Rejection) {
        self.rejected_count += 1;
        if self.rejected.len() < 16 {
            self.rejected.push((Candidate::new(node, store), why));
        }
    }
}

/// A bounded record of the attempts made by one extraction.
#[derive(Clone, Debug, Default)]
pub struct ExtractionDiagnostics {
    /// Attempts in chronological order. A subsequent entry indicates a retry.
    pub attempts: Vec<ExtractionAttempt>,
    /// Zero-based index of the winning attempt, including a retained earlier best.
    pub selected_attempt: Option<usize>,
}

impl ExtractionDiagnostics {
    /// Summarize the evidence for the returned content.
    pub fn confidence(&self) -> Confidence {
        let Some(index) = self.selected_attempt else {
            return Confidence::None;
        };
        match self.attempts.get(index) {
            None => Confidence::None,
            Some(a) if a.body_fallback || a.characters == 0 => Confidence::Low,
            Some(a) if index == 0 && a.outcome == AttemptOutcome::Accepted => Confidence::High,
            Some(_) => Confidence::Medium,
        }
    }
}
