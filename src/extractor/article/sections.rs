// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

//! Keep contiguous supporting material next to a high-scoring prose block.

use crate::diagnostics::{ExtractionAttempt, Rejection};
use crate::logging::logger::PerfLogger;
use crate::node_ext::NodeScoreStore;
use crate::parser::{NodeExt, NodeRef};
use crate::utils::{
    NEGATIVE_CLASSES_AND_IDS, UNLIKELY_ROLES, get_link_density, has_media, match_string_for_node,
};
use std::collections::HashSet;
use std::ops::Range;

/// Only local fragment links can establish a relationship with a footnote.
pub(super) fn local_targets(root: &NodeRef) -> HashSet<String> {
    root.select("a[href^='#']")
        .unwrap()
        .filter_map(|link| link.as_node().attr_value("href"))
        .filter(|href| href.len() > 1)
        .map(|href| href[1..].to_owned())
        .collect()
}

pub(super) fn is_footnote(node: &NodeRef) -> bool {
    node.element_name() == Some("aside")
        && node.attr_value("role").as_deref() == Some("doc-footnote")
}

pub(super) fn is_note(node: &NodeRef) -> bool {
    node.attr_value("role").as_deref() == Some("note")
        || node.attr_value("class").is_some_and(|classes| {
            classes
                .split_ascii_whitespace()
                .any(|class| matches!(class, "admonition" | "callout" | "note" | "warning" | "tip"))
        })
}

pub(super) fn preserve_tag(name: &str) -> bool {
    matches!(
        name,
        "h1" | "h2"
            | "h3"
            | "h4"
            | "h5"
            | "h6"
            | "pre"
            | "figure"
            | "table"
            | "blockquote"
            | "dl"
            | "details"
            | "math"
    )
}

fn supports_prose(node: &NodeRef, logger: &PerfLogger) -> bool {
    if NEGATIVE_CLASSES_AND_IDS.is_match(&match_string_for_node(node))
        || node
            .attr_value("role")
            .is_some_and(|r| UNLIKELY_ROLES.contains(r.as_str()))
    {
        return false;
    }
    match node.element_name() {
        Some("pre" | "math") => true,
        Some("details") => {
            node.select_first("summary").is_ok() && get_link_density(node, logger) < 0.25
        }
        // Lazy sources are promoted later, during cleanup of the selected blocks.
        Some("figure") => {
            node.select_first("figcaption").is_ok()
                && (has_media(node)
                    || node
                        .select_first("img[data-src], img[data-srcset], figure[data-src]")
                        .is_ok())
        }
        Some("table") => node.select_first("caption, th, thead").is_ok(),
        Some("aside" | "div") => is_note(node) && get_link_density(node, logger) < 0.25,
        Some("p" | "blockquote" | "dl" | "h1" | "h2" | "h3" | "h4" | "h5" | "h6") => {
            !node.text_contents().trim().is_empty() && get_link_density(node, logger) < 0.25
        }
        _ => false,
    }
}

/// Expand in either direction only inside a semantic article or section.
/// Do this before moving siblings so the decisions are independent of order.
pub(super) fn related_blocks(
    parent: &NodeRef,
    siblings: &[NodeRef],
    top: &NodeRef,
    logger: &PerfLogger,
) -> Range<usize> {
    let Some(index) = siblings.iter().position(|n| n == top) else {
        return 0..0;
    };
    let mut range = index..index + 1;
    if !matches!(parent.element_name(), Some("article" | "section"))
        || top.element_name() == Some("article")
    {
        return range;
    }
    while range.start > 0 && supports_prose(&siblings[range.start - 1], logger) {
        range.start -= 1;
    }
    while range.end < siblings.len() && supports_prose(&siblings[range.end], logger) {
        range.end += 1;
    }
    // Do not change the prose-only sibling heuristic just because a
    // nearby heading or a short dateline happens to be present.
    let has_supporting_block = range.clone().any(|i| {
        i != index
            && !matches!(
                siblings[i].element_name(),
                Some("h1" | "h2" | "h3" | "h4" | "h5" | "h6" | "p")
            )
    });
    if has_supporting_block {
        range
    } else {
        index..index + 1
    }
}

/// A section cluster needs two independent pieces of evidence. This avoids
/// turning a lone section plus an arbitrary neighbouring card into an article.
#[derive(Clone, Copy, PartialEq)]
enum Block {
    Chapter,
    Support,
    Interruption,
    Notes,
    Boundary,
}

pub(super) fn is_interruption(label: &str) -> bool {
    label
        .split(|c: char| !c.is_ascii_alphanumeric())
        .any(|token| {
            matches!(
                token,
                "ad" | "ads" | "advertisement" | "sponsor" | "newsletter" | "signup" | "subscribe"
            )
        })
}

fn classify(node: &NodeRef, logger: &PerfLogger) -> Block {
    if is_footnote(node) || node.attr_value("role").as_deref() == Some("doc-endnotes") {
        return Block::Notes;
    }
    let label = match_string_for_node(node).to_ascii_lowercase();
    if matches!(node.element_name(), Some("nav" | "article" | "footer"))
        || label
            .split(|c: char| !c.is_ascii_alphanumeric())
            .any(|t| matches!(t, "discussion" | "discussions" | "reviews"))
    {
        return Block::Boundary;
    }
    if is_interruption(&label) {
        return Block::Interruption;
    }
    if NEGATIVE_CLASSES_AND_IDS.is_match(&label)
        || node
            .attr_value("role")
            .is_some_and(|r| UNLIKELY_ROLES.contains(r.as_str()))
    {
        return Block::Boundary;
    }
    if node.element_name() == Some("section")
        && node.element_children().iter().any(|h| {
            matches!(h.element_name(), Some("h2" | "h3" | "h4" | "h5" | "h6"))
                && !h.text_contents().trim().is_empty()
        })
        && node.select_first("article,nav").is_err()
        && get_link_density(node, logger) < 0.25
        && (node.select("p").unwrap().any(|p| {
            let text = p.text_contents();
            let text = text.trim();
            text.chars().count() >= 25 || super::scorer::is_compact_sentence(text)
        }) || node
            .select_first("pre code,figure figcaption,table th")
            .is_ok())
    {
        Block::Chapter
    } else if supports_prose(node, logger)
        || (matches!(node.element_name(), Some("section" | "div"))
            && node.select_first("p").is_ok()
            && node.select_first("article,nav,h1,h2,h3,h4,h5,h6").is_err()
            && get_link_density(node, logger) < 0.25)
        || (node.element_name() == Some("header") && get_link_density(node, logger) < 0.25)
    {
        Block::Support
    } else {
        Block::Boundary
    }
}

/// Expand only inside the closest shared semantic container. Keep its own
/// attributes and source order. Never climb out of an independent article.
pub(super) fn join_sections(
    top: &NodeRef,
    store: &NodeScoreStore,
    logger: &PerfLogger,
    mut trace: Option<&mut ExtractionAttempt>,
) -> Option<NodeRef> {
    let mut child = None;
    for scope in std::iter::once(top.clone()).chain(top.ancestors()) {
        if matches!(scope.element_name(), Some("main" | "article" | "section"))
            && join_in_scope(&scope, child.as_ref(), store, logger, trace.as_deref_mut()).is_some()
        {
            return Some(scope);
        }
        if matches!(scope.element_name(), Some("article" | "main" | "body")) {
            break;
        }
        child = Some(scope);
    }
    None
}

fn join_in_scope(
    scope: &NodeRef,
    child: Option<&NodeRef>,
    store: &NodeScoreStore,
    logger: &PerfLogger,
    mut trace: Option<&mut ExtractionAttempt>,
) -> Option<()> {
    let nodes = scope.element_children();
    nodes
        .iter()
        .filter(|n| n.element_name() == Some("section"))
        .nth(1)?;
    let blocks: Vec<_> = nodes.iter().map(|n| classify(n, logger)).collect();
    let chapters = || (0..nodes.len()).filter(|&i| blocks[i] == Block::Chapter);
    let score = |i: usize| store.readability_score(&nodes[i]).unwrap_or_default();
    let seed = match child {
        Some(node) => chapters().find(|&i| &nodes[i] == node),
        None => chapters().max_by(|&i, &j| score(i).total_cmp(&score(j))),
    }?;
    let start = blocks[..seed]
        .iter()
        .rposition(|b| *b == Block::Boundary)
        .map_or(0, |i| i + 1);
    let end = (seed + 1..nodes.len())
        .find(|&i| blocks[i] == Block::Boundary)
        .unwrap_or(nodes.len());
    let range = start..end;
    // Require a second qualifying chapter within the same boundaries.
    chapters().filter(|i| range.contains(i)).nth(1)?;
    let targets = std::cell::LazyCell::new(|| {
        range
            .clone()
            .filter(|&i| matches!(blocks[i], Block::Chapter | Block::Support))
            .flat_map(|i| local_targets(&nodes[i]))
            .collect::<HashSet<_>>()
    });
    for (i, node) in nodes.iter().enumerate() {
        let why = if !range.contains(&i) {
            Rejection::Boundary
        } else if blocks[i] == Block::Interruption {
            Rejection::Interruption
        } else if blocks[i] == Block::Notes && !references_note(node, &targets) {
            Rejection::UnlinkedNote
        } else {
            continue;
        };
        if let Some(t) = trace.as_deref_mut() {
            t.reject(node, store, why);
        }
        node.detach();
    }
    Some(())
}

pub(super) fn references_note(node: &NodeRef, targets: &HashSet<String>) -> bool {
    std::iter::once(node.clone())
        .chain(node.descendants())
        .any(|n| n.attr_value("id").is_some_and(|id| targets.contains(&id)))
}
