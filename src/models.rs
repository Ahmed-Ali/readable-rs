// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

use crate::node_ext::NodeScoreStore;
use crate::parser::NodeRef;
use std::collections::HashSet;

/// Metadata extracted from a page's `<meta>` tags, JSON-LD, and heuristic
/// byline / title detection.  Used internally during extraction; the fields
/// are surfaced on [`Product`].
#[derive(Debug, Clone)]
pub struct Metadata {
    /// The page title, cleaned and de-duplicated against site-name suffixes.
    pub title: String,
    /// The article author / byline string, if one could be detected.
    pub by_line: String,
    /// The site name (e.g. from `og:site_name`).
    pub sitename: String,
    /// A short excerpt / description (e.g. from `og:description`).
    pub excerpt: String,
    /// An ISO-8601 publish timestamp, if present in the page metadata.
    pub published_time: String,
}

/// The output of [`crate::extract`].  Contains the extracted article content
/// as a DOM subtree together with any metadata that was found.
#[derive(Debug, Clone, Default)]
pub struct Product {
    /// The cleaned page / article title.
    pub title: String,
    /// The extracted content subtree, or `None` if no article content could
    /// be identified.  Serialise to HTML with `.as_ref().map(|n| n.to_string())`.
    pub content: Option<NodeRef>,
    /// The author / byline string, if detected.
    pub by_line: String,
    /// The dominant text direction (`"ltr"` or `"rtl"`), inferred from
    /// ancestor `dir` attributes of the top candidate.  Empty string if unknown.
    pub dir: String,
    /// The site name from page metadata.
    pub sitename: String,
    /// A short excerpt / description from page metadata.
    pub excerpt: String,
    /// An ISO-8601 publish timestamp from page metadata.
    pub published_time: String,
    /// The language the page declares on `<html lang>`, as "en" or "pt-BR".
    /// Empty string if it declares none.
    pub lang: String,
    /// The per-node score store produced during scoring.  Useful for
    /// introspection / debugging; not needed for normal consumers.
    pub score_store: NodeScoreStore,
}

/// Knobs that control the behaviour of the extraction algorithm.
///
/// All fields have sensible defaults via [`Default`]; start there and only
/// override what you need.
///
/// # Examples
///
/// ```rust
/// use readable_rs::ExtractOptions;
///
/// let mut opts = ExtractOptions::default();
/// opts.char_threshold = 200;   // accept shorter articles
/// opts.remove_style_tags = false; // keep <style> elements
/// ```
#[derive(Debug, Clone)]
pub struct ExtractOptions {
    /// Enable extra `eprintln!` tracing inside the algorithm (gated behind
    /// `debug_assertions` in release builds).
    pub debug: bool,
    /// Strip all `<style>` elements from the document before extraction.
    pub remove_style_tags: bool,
    /// Flatten responsive pictures to a single image, prefer a nonempty
    /// `src` or the first source candidate, and remove embedded frames and
    /// objects. The caller still handles asset packaging and sanitization.
    pub ready_for_epub: bool,
    /// Remove elements whose class / id / role strongly suggest they are
    /// navigation, ads, or other non-content.  Disabling this is one of the
    /// retry strategies when the first pass yields too little text.
    pub strip_unlikelys: bool,
    /// Use class-name / id heuristics (positive/negative word lists) to
    /// adjust candidate scores. Cleanup rules can still use class names.
    pub weight_classes: bool,
    /// Preserve all CSS classes. When false, keep only the page marker
    /// and [`classes_to_preserve`][Self::classes_to_preserve].
    pub keep_classes: bool,
    /// The set of class names that are *always* kept even when
    /// [`keep_classes`][Self::keep_classes] is `false`.  Readability's own
    /// marker classes (e.g. `"page"`) are added automatically.
    pub classes_to_preserve: HashSet<String>,
    /// Apply the "clean conditionally" pass, which removes elements with
    /// low content density (few commas, high link density, etc.).
    /// Disabling is the third retry strategy.
    pub clean_conditionally: bool,
    /// Maximum elements passed to scoring per attempt. Zero means unlimited.
    /// An over-limit attempt stops retries and returns the best earlier result
    /// or metadata alone. This does not limit initial HTML parsing.
    pub max_elements_to_parse: u16,
    /// How many top-scoring candidate nodes to retain before picking the
    /// winner.  Higher values make the algorithm slightly more robust against
    /// mis-scored nodes.
    pub n_top_candidates: u16,
    /// Character count at which retries stop. If no attempt reaches it, the
    /// longest meaningful result wins. Earlier attempts win ties.
    pub char_threshold: u16,
    /// An additive modifier applied to the link-density thresholds used in
    /// the "clean conditionally" pass.  Positive values make the filter
    /// more lenient (tolerate higher link density).
    pub link_density_modifier: f64,
    /// The title is the page's one `<h1>`, so every `<h1>` in the content is
    /// turned into an `<h2>`. When `false` (the reference behaviour) that is
    /// all: a section written as `<h1>` lands on the level of its `<h2>`
    /// sub-sections. When `true`, the headings below move down with it
    /// (`<h2>` to `<h3>` and so on), so the content keeps its outline.
    pub keep_heading_hierarchy: bool,
}

impl Default for ExtractOptions {
    fn default() -> ExtractOptions {
        ExtractOptions {
            debug: false,
            remove_style_tags: true,
            ready_for_epub: false,
            strip_unlikelys: true,
            weight_classes: true,
            keep_classes: true,
            classes_to_preserve: HashSet::new(),
            clean_conditionally: true,
            max_elements_to_parse: 0,
            n_top_candidates: 5,
            char_threshold: 500,
            link_density_modifier: 0.0,
            keep_heading_hierarchy: false,
        }
    }
}
