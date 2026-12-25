// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

mod cleaner;
pub(super) use cleaner::reconcile_title;
mod scorer;
mod sections;
mod utils;

use crate::diagnostics::{
    AttemptOutcome, Candidate, ExtractionAttempt, ExtractionDiagnostics, Rejection,
};
use crate::logging::logger::*;
use crate::logging::logging_defs::*;
use crate::media::{fix_lazy_images, has_usable_media, is_possibly_useful_video_node};
use crate::models::ExtractOptions;
use crate::node_ext::{NodeScoreExt, NodeScoreStore};
use crate::parser::{NodeExt, NodeRef, new_html_element, parse_html};
use crate::utils::*;
use std::cell::LazyCell;
use std::collections::HashSet;
use std::sync::LazyLock;
use utils::*;

pub static ALTER_TO_DIV_EXCEPTIONS: LazyLock<HashSet<&'static str>> =
    LazyLock::new(|| HashSet::from(["div", "article", "section", "p", "ol", "ul"]));

const DEFAULT_CONTENT_ID: &str = "readability-page-1";
const DEFAULT_CONTENT_CLASS: &str = "page";

/// The result of the article-content extraction phase.
pub struct ContentData {
    /// The extracted content subtree, wrapped in a `<div id="readability-page-1">`.
    pub content: NodeRef,
    /// The byline / author string detected during the cleaning pass, if any.
    pub by_line: String,
    /// The text-direction (`"ltr"` / `"rtl"`) inferred from the top
    /// candidate's ancestor `dir` attributes.  Empty when no `dir` was found.
    pub article_dir: String,
    pub score_store: NodeScoreStore,
}

struct ContentParser<'a> {
    document: NodeRef,
    logger: &'a PerfLogger,
    options: ExtractOptions,
    article_title: String,
    initial_by_line: Option<String>,
}

impl<'a> ContentParser<'a> {
    fn new(
        document: NodeRef,
        article_title: String,
        options: ExtractOptions,
        initial_by_line: Option<String>,
        logger: &PerfLogger,
    ) -> ContentParser<'_> {
        ContentParser {
            document,
            logger,
            options,
            article_title,
            initial_by_line,
        }
    }

    fn remove_nodes_conditionally(
        &self,
        article_content: &NodeRef,
        tags_to_remove: &[&str],
        store: &NodeScoreStore,
    ) {
        if self.options.clean_conditionally {
            let link_density_modifier = self.options.link_density_modifier;
            for tag_name in tags_to_remove {
                let is_list = tag_name == &"ul" || tag_name == &"ol";
                remove_nodes(article_content, tag_name, |node, tag| {
                    is_safe_to_remove_node(
                        node,
                        tag,
                        is_list,
                        link_density_modifier,
                        self.logger,
                        store,
                    )
                });
            }
        }
    }

    fn prep_article(
        &self,
        article_content: &NodeRef,
        logger: &PerfLogger,
        store: &mut NodeScoreStore,
    ) {
        clean_presentation_styles(article_content);

        // Check for data tables before we continue, to avoid removing items in
        // those tables, which will often be isolated even though they're
        // visually linked to other content-ful elements (text, images, etc.).
        mark_data_tables_in_node(article_content, store);

        fix_lazy_images(article_content);
        if self.options.ready_for_epub {
            crate::select_image_sources(article_content, crate::ImageSelection::Static);
        }

        // Clean out junk from the article content
        self.remove_nodes_conditionally(article_content, &["form", "fieldset"], store);

        for t in &["object", "embed", "iframe"] {
            remove_nodes(article_content, t, |node, tag| {
                self.options.ready_for_epub || !is_possibly_useful_video_node(node, tag)
            });
        }

        // Remove known gallery widgets that shouldn't appear in reader view.
        remove_nodes(article_content, "div", |node, _| {
            node.attr_value("data-scald-gallery").is_some()
        });

        let targets = LazyCell::new(|| sections::local_targets(article_content));
        remove_nodes(article_content, "aside", |n, _| {
            if sections::is_footnote(n) {
                return !n.attr_value("id").is_some_and(|id| targets.contains(&id));
            }
            !sections::is_note(n)
        });
        for t in &["footer", "link"] {
            remove_nodes(article_content, t, |_, _| true);
        }

        // Clean out elements with little content that have "share" in their id/class combinations from final top candidates,
        // which means we don't remove the top candidates even they have "share".
        for n in article_content.children() {
            remove_matched_nodes(&n, |node, match_str| {
                SHARE_ELEMENTS_REGEX.is_match(match_str)
                    && node.text_contents().chars().count() < self.options.char_threshold as usize
            });
        }

        // Strip code controls without discarding a sample nested inside a toolbar.
        remove_nodes(article_content, "[role=toolbar]", |n, _| {
            n.select_first("code,pre").is_err()
                && (has_ancestor_tag(n, "pre", 1)
                    || n.parent()
                        .is_some_and(|p| p.children().any(|c| c.element_name() == Some("pre"))))
        });
        for t in &["input", "textarea", "select", "button"] {
            remove_nodes(article_content, t, |_, _| true);
        }

        for t in &["h1", "h2"] {
            remove_nodes(article_content, t, |node, _| {
                get_class_and_id_weight(node) < 0
            });
        }

        // Comment counters in article headers can reappear on relaxed passes.
        remove_nodes(article_content, "header p", |node, _| {
            match_string_for_node(node).contains("comments")
                && get_link_density(node, logger) >= 0.9
        });

        // Drop controls and linked branding before checking for meaningful graphics.
        remove_nodes(article_content, "svg", |node, _| {
            let label = node
                .attr_value("aria-label")
                .unwrap_or_default()
                .to_lowercase();
            (label.contains("zoom") && label.contains("icon"))
                || (match_string_for_node(node).to_lowercase().contains("logo")
                    && has_ancestor_tag(node, "a", 1)
                    && has_ancestor_tag(node, "h2", 2))
        });

        // Do these last as the previous stuff may have removed junk
        // that will affect these
        self.remove_nodes_conditionally(article_content, &["table", "ul"], store);
        self.remove_nodes_conditionally(article_content, &["div"], store);
        // A date left on its own after removing the byline is metadata.
        remove_nodes(article_content, "header", |header, _| {
            header.select_first("time").is_ok_and(|time| {
                header.text_contents().trim() == time.text_contents().trim() && !has_media(header)
            })
        });
        for t in &["div", "section"] {
            remove_nodes(article_content, t, |node, _| {
                let inner = get_normalized_text_content(node, logger);
                matches_ad_or_loading(inner.as_str())
            });
        }
        // The title is the page's one <h1>, so an <h1> in the content moves
        // down a level. When asked to keep the outline, the headings under
        // it move down with it, deepest first, so a section and its
        // sub-sections stay a level apart.
        if self.options.keep_heading_hierarchy && article_content.select_first("h1").is_ok() {
            for (from, to) in [("h5", "h6"), ("h4", "h5"), ("h3", "h4"), ("h2", "h3")] {
                rename_tags_with_selector(article_content, from, to);
            }
        }
        rename_tags_with_selector(article_content, "h1", "h2");

        apply(article_content, &["br"], |br, _| {
            if br
                .ancestors()
                .any(|n| matches!(n.element_name(), Some("pre" | "code")))
            {
                return;
            }
            // Leave named paragraphs in place as link targets, without
            // the extra line break used for visual spacing.
            let spacer = br.parent().is_some_and(|p| {
                p.element_name() == Some("p") && p.children().all(|n| is_whitespace_node(&n))
            });
            if spacer
                || next_element(br.next_sibling()).is_some_and(|n| n.element_name() == Some("p"))
            {
                remove_spacing_node(br);
            }
        });

        apply(article_content, &["table"], |table, _| {
            if table.is_readability_data_table(store) {
                return;
            }
            let tbody = if contains_single_tag_in_element(table, "tbody") {
                table.first_element_child().unwrap()
            } else {
                table.clone()
            };

            if contains_single_tag_in_element(&tbody, "tr") {
                let row = tbody.first_element_child().unwrap();
                if contains_single_tag_in_element(&row, "td") {
                    let cell = row.first_element_child().unwrap();
                    let new_tag_name = if test_all_siblings(cell.first_child(), is_phrasing_content)
                    {
                        "p"
                    } else {
                        "div"
                    };

                    let cell = cell.clone_and_rename_element(new_tag_name);
                    table.insert_after(cell);
                    table.detach();
                }
            }
        });

        // Detaching from a live descendants iterator loses the path to the
        // next sibling. Work from the leaves up on a stable snapshot.
        let elements: Vec<_> = article_content
            .descendants()
            .filter(|n| n.as_element().is_some())
            .collect();
        let mut removed = 0;
        for node in elements.into_iter().rev() {
            if is_empty_node(&node) {
                node.detach();
                removed += 1;
            }
        }
        if self.options.debug && cfg!(debug_assertions) {
            eprintln!("readable-rs: removed {removed} empty elements");
        }
    }

    fn parse_once(
        &self,
        document: &NodeRef,
        mut trace: Option<&mut ExtractionAttempt>,
    ) -> Option<ContentData> {
        let logger = self.logger;
        let mut by_line = self.initial_by_line.clone();
        let mut score_store = NodeScoreStore::default();
        let elements = cleaner::clean(
            document,
            &mut by_line,
            self.options.strip_unlikelys,
            &self.article_title,
            logger,
        );
        if let Some(t) = trace.as_deref_mut() {
            t.scoring_elements = elements.len();
        }
        let limit = usize::from(self.options.max_elements_to_parse);
        if limit != 0 && elements.len() > limit {
            if let Some(t) = trace {
                t.outcome = AttemptOutcome::ScoringLimit;
            }
            if self.options.debug && cfg!(debug_assertions) {
                eprintln!(
                    "readable-rs: skipping {} scoring candidates (limit {limit})",
                    elements.len()
                );
            }
            return None;
        }
        // A hidden body may have been detached during cleaning.
        let body = document.select_first("body").ok()?;
        let result = scorer::score_elements(
            &elements,
            &mut score_store,
            self.options.weight_classes,
            self.options.n_top_candidates as usize,
            body.as_node(),
            logger,
        );
        if let Some(t) = trace.as_deref_mut() {
            t.candidates = result
                .ranked
                .iter()
                .take(16)
                .map(|n| Candidate::new(n, &score_store))
                .collect();
            t.body_fallback = result.had_to_create_top_candidate_node;
        }
        let joined = sections::join_sections(
            &result.top_candidate,
            &score_store,
            logger,
            trace.as_deref_mut(),
        );
        let grouped = joined.is_some();
        let top = joined.unwrap_or(result.top_candidate);
        if let Some(t) = trace.as_deref_mut() {
            t.selected = Some(Candidate::new(&top, &score_store));
            t.joined_sections = grouped;
        }
        if self.options.debug && cfg!(debug_assertions) {
            eprintln!(
                "readable-rs: selected <{}> from {} scoring elements (body fallback={})",
                top.element_name().unwrap_or_default(),
                elements.len(),
                result.had_to_create_top_candidate_node
            );
        }
        let article_dir = std::iter::once(top.clone())
            .chain(top.ancestors())
            .find_map(|node| node.attr_value("dir"))
            .unwrap_or_default();
        let parent = top.parent()?;
        let content = new_html_element("div");
        let siblings = parent.element_children();
        let section = sections::related_blocks(&parent, &siblings, &top, logger);
        let targets = LazyCell::new(|| sections::local_targets(&top));
        for (i, sibling) in siblings.into_iter().enumerate() {
            if grouped && sibling != top {
                if let Some(t) = trace.as_deref_mut() {
                    t.reject(&sibling, &score_store, Rejection::Boundary);
                }
                continue;
            }
            let footnote = sections::is_footnote(&sibling)
                || sibling.attr_value("role").as_deref() == Some("doc-endnotes");
            let linked = footnote
                && matches!(parent.element_name(), Some("article" | "section" | "main"))
                && sections::references_note(&sibling, &targets);
            if section.contains(&i)
                || linked
                || (!footnote && should_append_sibling(&sibling, &top, logger, &score_store))
            {
                let name = sibling.element_name()?;
                if ALTER_TO_DIV_EXCEPTIONS.contains(name)
                    || sections::preserve_tag(name)
                    || footnote
                    || sections::is_note(&sibling)
                {
                    content.append(sibling);
                } else {
                    content.append(sibling.clone_and_rename_element("div"));
                }
            } else if let Some(t) = trace.as_deref_mut() {
                t.reject(
                    &sibling,
                    &score_store,
                    if footnote {
                        Rejection::UnlinkedNote
                    } else {
                        Rejection::WeakSibling
                    },
                );
            }
        }

        self.prep_article(&content, logger, &mut score_store);
        let page = if result.had_to_create_top_candidate_node {
            top
        } else {
            let page = new_html_element("div");
            move_children(&content, &page);
            content.append(page.clone());
            page
        };
        {
            let mut attrs = page.as_element()?.attributes.borrow_mut();
            attrs.insert("id", DEFAULT_CONTENT_ID.to_owned());
            attrs.insert("class", DEFAULT_CONTENT_CLASS.to_owned());
        }
        Some(ContentData {
            content,
            article_dir,
            by_line: by_line.unwrap_or_default(),
            score_store,
        })
    }

    fn relax_options(&mut self) -> bool {
        if self.options.strip_unlikelys {
            self.options.strip_unlikelys = false;
        } else if self.options.weight_classes {
            self.options.weight_classes = false;
        } else if self.options.clean_conditionally {
            self.options.clean_conditionally = false;
        } else {
            return false;
        }
        true
    }

    fn parse(&mut self, mut report: Option<&mut ExtractionDiagnostics>) -> Option<ContentData> {
        let logger = self.logger;
        start_span!(logger, PARSE_CONTENT);
        // Cleaning moves and detaches nodes. Each retry needs a fresh prepared
        // document and all of its own metadata, including the score map.
        let prepared = (self.options.strip_unlikelys
            || self.options.weight_classes
            || self.options.clean_conditionally)
            .then(|| self.document.to_string());
        let mut document = self.document.clone();
        let mut best = None;
        let mut best_length = 0;
        loop {
            let trace = report.as_deref_mut().map(|r| {
                r.attempts.push(ExtractionAttempt::new(&self.options));
                r.attempts.last_mut().unwrap()
            });
            let Some(attempt) = self.parse_once(&document, trace) else {
                break;
            };
            let length = get_normalized_text_length(&attempt.content, logger);
            if self.options.debug && cfg!(debug_assertions) {
                eprintln!(
                    "readable-rs: {length} characters (strip_unlikelys={}, weight_classes={}, clean_conditionally={})",
                    self.options.strip_unlikelys,
                    self.options.weight_classes,
                    self.options.clean_conditionally
                );
            }
            // Keep the stricter result on ties. A threshold of zero still
            // requires meaningful content.
            let meaningful = length > 0 || has_usable_media(&attempt.content);
            let improved = length > best_length || (best.is_none() && meaningful);
            if let Some(r) = report.as_deref_mut() {
                let t = r.attempts.last_mut().unwrap();
                t.characters = length;
                t.outcome = if !meaningful {
                    AttemptOutcome::Empty
                } else if length < self.options.char_threshold as usize {
                    AttemptOutcome::BelowThreshold
                } else {
                    AttemptOutcome::Accepted
                };
                if improved {
                    r.selected_attempt = Some(r.attempts.len() - 1);
                }
            }
            if improved {
                best_length = length;
                best = Some(attempt);
            }
            if (best.is_some() && best_length >= self.options.char_threshold as usize)
                || !self.relax_options()
            {
                break;
            }
            document = parse_html(prepared.as_deref()?);
        }
        end_span!(logger, PARSE_CONTENT);
        best
    }
}

/// Extract from the prepared DOM, relaxing heuristics for short results.
pub fn get_content(
    document: NodeRef,
    options: ExtractOptions,
    article_title: String,
    initial_by_line: Option<String>,
    logger: &PerfLogger,
    report: Option<&mut ExtractionDiagnostics>,
) -> Option<ContentData> {
    ContentParser::new(document, article_title, options, initial_by_line, logger).parse(report)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::logging::logger::PerfLogger;
    use std::panic::{AssertUnwindSafe, catch_unwind};

    fn new_logger() -> PerfLogger {
        PerfLogger::new(vec![])
    }

    #[test]
    fn parse_no_body_does_not_panic_with_debug_false() {
        let doc = new_html_element("div");
        let logger = new_logger();
        let options = ExtractOptions::default();
        let mut parser = ContentParser::new(doc, "title".to_string(), options, None, &logger);
        let res = catch_unwind(AssertUnwindSafe(|| parser.parse(None)));
        assert!(res.is_ok());
    }

    #[test]
    fn parse_no_body_does_not_panic_with_debug_true() {
        let doc = new_html_element("div");
        let logger = new_logger();
        let options = ExtractOptions {
            debug: true,
            ..Default::default()
        };
        let mut parser = ContentParser::new(doc, "title".to_string(), options, None, &logger);
        let res = catch_unwind(AssertUnwindSafe(|| parser.parse(None)));
        assert!(res.is_ok());
    }
}
