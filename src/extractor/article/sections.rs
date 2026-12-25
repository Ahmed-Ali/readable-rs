// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

//! Keep contiguous supporting material next to a high-scoring prose block.

use crate::logging::logger::PerfLogger;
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
