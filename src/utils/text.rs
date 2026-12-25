// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

use super::*;

/// Compute the ratio of link-text length to total text length inside `node`.
/// Anchor links whose `href` is a bare hash (`#…`) contribute at only 30 %
/// of their actual length, because in-page navigation links are common in
/// legitimate content.  Returns `0.0` when the node has no text at all.
pub fn get_link_density(node: &NodeRef, logger: &PerfLogger) -> f64 {
    start_span!(logger, GET_LINK_DENSITY);
    let mut link_length = 0.0_f64;
    add_point_to_span_str!(logger, GET_LINK_DENSITY, "sum_link_text_lengths_begin");
    for a in select_descendants(node, "a") {
        let mut coefficient = 1.0;
        if let Some(href) = a.attr_value("href")
            && href.trim().starts_with('#')
        {
            coefficient = 0.3;
        }
        link_length += get_normalized_text_length(&a, logger) as f64 * coefficient;
    }
    add_point_to_span_str!(logger, GET_LINK_DENSITY, "sum_link_text_lengths_end");
    let result = if link_length == 0.0 {
        annotate_span_str!(logger, GET_LINK_DENSITY, "no linked text");
        0.0
    } else {
        link_length / get_normalized_text_length(node, logger).max(1) as f64
    };
    end_span!(logger, GET_LINK_DENSITY);
    result
}

/// Count without materializing the concatenated DOM text. A whitespace
/// run that spans adjacent inline elements still contributes just one.
pub(crate) fn get_normalized_text_length(node: &NodeRef, logger: &PerfLogger) -> usize {
    start_span!(logger, NORMALIZE_AND_COUNT_CHARS);
    let mut count = 0;
    let mut pending_space = false;
    for n in std::iter::once(node.clone()).chain(node.descendants()) {
        if let Some(text) = n.as_text() {
            for c in text.borrow().chars() {
                if c.is_whitespace() {
                    pending_space = count > 0;
                } else {
                    count += 1 + usize::from(pending_space);
                    pending_space = false;
                }
            }
        }
    }
    end_span!(logger, NORMALIZE_AND_COUNT_CHARS);
    count
}

/// Extract the full text content of `node` and collapse all runs of
/// whitespace into single spaces (leading/trailing whitespace is trimmed).
pub fn get_normalized_text_content(node: &NodeRef, logger: &PerfLogger) -> String {
    start_span!(logger, NORMALIZE_NODE_TEXT);

    add_point_to_span_str!(logger, NORMALIZE_NODE_TEXT, "get_text_contents_begin");
    let txt = node.text_contents();
    add_point_to_span_str!(logger, NORMALIZE_NODE_TEXT, "get_text_contents_end");
    add_point_to_span_str!(logger, NORMALIZE_NODE_TEXT, "remove_duplicate_spaces_begin");
    let txt = normalize_text(txt.trim());
    add_point_to_span_str!(logger, NORMALIZE_NODE_TEXT, "remove_duplicate_spaces_end");
    end_span!(logger, NORMALIZE_NODE_TEXT);
    txt
}

static NORMALIZE_REGEX: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\s{2,}").unwrap());

/// Collapse every run of two or more whitespace characters in `src` into a
/// single ASCII space.
pub fn normalize_text(src: &str) -> String {
    NORMALIZE_REGEX.replace_all(src, " ").into_owned()
}

/// Return `true` if `text` (after trimming and zero-width-space removal)
/// is a known ad or "loading …" placeholder in any supported language
/// (English, French, Spanish, German, Chinese, Russian).
pub fn matches_ad_or_loading(text: &str) -> bool {
    // No recognized label exceeds 13 characters, even with an ellipsis.
    // Limit work on long article containers before allocating or case folding.
    let mut compact = String::new();
    for (i, c) in text
        .chars()
        .filter(|c| !c.is_whitespace() && *c != '\u{200b}' && *c != '\u{feff}')
        .enumerate()
    {
        if i >= 13 {
            return false;
        }
        compact.push(c);
    }
    let label = compact.to_lowercase();
    if matches!(
        label.as_str(),
        "ad" | "advertising"
            | "advertisement"
            | "pub"
            | "publicite"
            | "publicité"
            | "werb"
            | "werbung"
            | "广告"
            | "реклама"
            | "anuncio"
    ) {
        return true;
    }
    let base = label
        .strip_suffix("...")
        .or_else(|| label.strip_suffix('…'))
        .unwrap_or(&label);
    matches!(
        base,
        "loading" | "正在加载" | "загрузка" | "chargement" | "cargando"
    )
}

/// Like [`normalize_text`], but preserves Unicode non-breaking and
/// typographic space characters (U+00A0, U+2000–U+200A, etc.) instead
/// of collapsing them.  Used when generating the final output so that
/// intentional non-breaking spaces survive.
pub fn normalize_text_preserve_nbsp(src: &str) -> String {
    let mut out = String::new();
    let mut in_ws = false;
    for ch in src.chars() {
        if is_preserved_unicode_space(ch) {
            out.push(ch);
            in_ws = false;
            continue;
        }
        if is_ascii_whitespace(ch) {
            if !in_ws {
                out.push(' ');
                in_ws = true;
            }
        } else {
            out.push(ch);
            in_ws = false;
        }
    }
    out
}

fn is_ascii_whitespace(ch: char) -> bool {
    matches!(ch, ' ' | '\t' | '\n' | '\r' | '\x0C')
}

fn is_preserved_unicode_space(ch: char) -> bool {
    matches!(
        ch,
        '\u{00A0}' | // NO-BREAK SPACE
        '\u{1680}' | // OGHAM SPACE MARK
        '\u{2000}' | '\u{2001}' | '\u{2002}' | '\u{2003}' | '\u{2004}' |
        '\u{2005}' | '\u{2006}' | '\u{2007}' | '\u{2008}' | '\u{2009}' |
        '\u{200A}' | // EN/EM/THIN/HAIR spaces
        '\u{202F}' | // NARROW NO-BREAK SPACE
        '\u{205F}' | // MEDIUM MATHEMATICAL SPACE
        '\u{3000}' // IDEOGRAPHIC SPACE
    )
}

/// Compute a similarity score between two strings in the range `[0.0, 1.0]`.
///
/// The algorithm tokenises both strings on non-alphanumeric boundaries,
/// lowercases, then measures how much of `text_b`'s token sequence is
/// *not* present in `text_a`.  A score of `1.0` means `text_b`'s tokens
/// are a subset of `text_a`'s; `0.0` means no overlap.  Used to detect
/// when an `<h1>` / `<h2>` duplicates the page title.
pub fn text_similarity(text_a: &str, text_b: &str) -> f64 {
    if !text_a.trim().is_empty() && normalize_text(text_a.trim()) == normalize_text(text_b.trim()) {
        return 1.0;
    }
    let tokens_a: HashSet<String> = TOKENIZE_REGEX
        .split(&text_a.to_lowercase())
        .filter(|s| !s.is_empty())
        .map(|s| s.to_string())
        .collect();
    let tokens_b: Vec<String> = TOKENIZE_REGEX
        .split(&text_b.to_lowercase())
        .filter(|s| !s.is_empty())
        .map(|s| s.to_string())
        .collect();

    if tokens_a.is_empty() || tokens_b.is_empty() {
        return 0.0;
    }

    let uniq_tokens_b: Vec<&String> = tokens_b.iter().filter(|t| !tokens_a.contains(*t)).collect();
    let uniq_len: usize = uniq_tokens_b
        .iter()
        .map(|s| s.chars().count())
        .sum::<usize>()
        + uniq_tokens_b.len().saturating_sub(1);
    let total_len: usize = tokens_b.iter().map(|s| s.chars().count()).sum::<usize>()
        + tokens_b.len().saturating_sub(1);
    let distance_b = uniq_len as f64 / total_len as f64;
    1.0 - distance_b
}

/// Decode the five named HTML entities (`&quot;` `&amp;` `&apos;` `&lt;`
/// `&gt;`) and all numeric character references (`&#…;` / `&#x…;`) in
/// `value`.  Invalid code points are replaced with U+FFFD.
pub fn unescape_html_entities(value: &str) -> String {
    if value.is_empty() {
        return value.to_string();
    }

    let replaced =
        UNESCAPE_NAMED_ENTITIES.replace_all(value, |caps: &regex::Captures| {
            match caps.get(0).map(|m| m.as_str()).unwrap_or_default() {
                "&quot;" => "\"",
                "&amp;" => "&",
                "&apos;" => "'",
                "&lt;" => "<",
                "&gt;" => ">",
                _ => "",
            }
        });

    let replaced = UNESCAPE_NUMERIC_ENTITIES.replace_all(&replaced, |caps: &regex::Captures| {
        let num = if let Some(hex) = caps.get(1) {
            u32::from_str_radix(hex.as_str(), 16).unwrap_or(0)
        } else if let Some(dec) = caps.get(2) {
            dec.as_str().parse::<u32>().unwrap_or(0)
        } else {
            0
        };

        let num = if num == 0 || num > 0x10FFFF || (0xD800..=0xDFFF).contains(&num) {
            0xFFFD
        } else {
            num
        };
        std::char::from_u32(num).unwrap_or('\u{FFFD}').to_string()
    });

    replaced.into_owned()
}

/// Normalise whitespace in every text node under `root`, merging adjacent
/// text nodes and collapsing runs of whitespace while preserving
/// non-breaking spaces.  Content inside `<pre>`, `<code>`, `<textarea>`,
/// `<script>`, `<style>`, `<svg>`, and `<math>` is left untouched.
pub fn normalize_text_nodes(root: &NodeRef) {
    let skip_tags = ["pre", "code", "textarea", "script", "style", "svg", "math"];
    let nodes: Vec<_> = root.descendants().collect();
    for n in nodes {
        if let Some(text) = n.as_text() {
            // Whitespace is content anywhere inside these, not only directly
            // under them: a highlighter wraps the lines of a <pre> in spans
            let inside_skipped_tag = n.ancestors().any(|ancestor| {
                ancestor
                    .element_name()
                    .is_some_and(|tag| skip_tags.contains(&tag.to_lowercase().as_str()))
            });
            if inside_skipped_tag {
                continue;
            }
            let current = text.borrow().to_string();
            if let Some(next) = n.next_sibling()
                && let Some(next_text) = next.as_text()
            {
                let merged = format!("{}{}", current, next_text.borrow());
                let normalized = normalize_text_preserve_nbsp(merged.as_str());
                let new_node = NodeRef::new_text(normalized);
                n.insert_after(new_node);
                n.detach();
                next.detach();
                continue;
            }
            let normalized = normalize_text_preserve_nbsp(current.as_str());
            if normalized.trim().is_empty() {
                let prev = n.previous_sibling();
                let next = n.next_sibling();
                match (prev.clone(), next.clone()) {
                    (Some(prev_node), Some(next_node)) => {
                        // Between two inline elements the space is all that
                        // keeps their words apart: "<b>Score</b> <i>15</i>"
                        if prev_node.as_text().is_none()
                            && next_node.as_text().is_none()
                            && is_phrasing_content(&prev_node)
                            && is_phrasing_content(&next_node)
                        {
                            n.insert_before(NodeRef::new_text(" "));
                        }
                        if let Some(prev_text) = prev_node.as_text() {
                            let mut prev_val = prev_text.borrow().to_string();
                            if let Some(last) = prev_val.chars().last()
                                && is_phrasing_content(&prev_node)
                                && !is_ascii_whitespace(last)
                                && !is_preserved_unicode_space(last)
                            {
                                prev_val.push(' ');
                                let new_prev = NodeRef::new_text(normalize_text_preserve_nbsp(
                                    prev_val.as_str(),
                                ));
                                prev_node.insert_before(new_prev);
                                prev_node.detach();
                            }
                        }
                        if let Some(next_text) = next_node.as_text() {
                            let mut next_val = next_text.borrow().to_string();
                            if let Some(first) = next_val.chars().next()
                                && is_phrasing_content(&next_node)
                                && !is_ascii_whitespace(first)
                                && !is_preserved_unicode_space(first)
                            {
                                next_val.insert(0, ' ');
                                let new_next = NodeRef::new_text(normalize_text_preserve_nbsp(
                                    next_val.as_str(),
                                ));
                                next_node.insert_before(new_next);
                                next_node.detach();
                            }
                        }
                    }
                    (None, Some(next_node)) => {
                        if is_phrasing_content(&next_node) {
                            if let Some(next_text) = next_node.as_text() {
                                let mut next_val = next_text.borrow().to_string();
                                if let Some(first) = next_val.chars().next()
                                    && !is_ascii_whitespace(first)
                                    && !is_preserved_unicode_space(first)
                                {
                                    next_val.insert(0, ' ');
                                    let new_next = NodeRef::new_text(normalize_text_preserve_nbsp(
                                        next_val.as_str(),
                                    ));
                                    next_node.insert_before(new_next);
                                    next_node.detach();
                                }
                            } else {
                                next_node.insert_before(NodeRef::new_text(" "));
                            }
                        }
                    }
                    (Some(prev_node), None) if is_phrasing_content(&prev_node) => {
                        if let Some(prev_text) = prev_node.as_text() {
                            let mut prev_val = prev_text.borrow().to_string();
                            if let Some(last) = prev_val.chars().last()
                                && !is_ascii_whitespace(last)
                                && !is_preserved_unicode_space(last)
                            {
                                prev_val.push(' ');
                                let new_prev = NodeRef::new_text(normalize_text_preserve_nbsp(
                                    prev_val.as_str(),
                                ));
                                prev_node.insert_before(new_prev);
                                prev_node.detach();
                            }
                        } else {
                            prev_node.insert_after(NodeRef::new_text(" "));
                        }
                    }
                    _ => {}
                }
                n.detach();
                continue;
            }
            if normalized != current {
                let new_node = NodeRef::new_text(normalized);
                n.insert_after(new_node);
                n.detach();
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::parse_html;

    #[test]
    fn streaming_length_matches_normalization_across_nodes() {
        let logger = PerfLogger::new(vec![]);
        for html in [
            "<p>   </p>",
            "<p> 中 <i> 文 </i>  word\n<b>\t final </b></p>",
            "<p>é&nbsp; \n東京🙂</p>",
        ] {
            let doc = parse_html(html);
            assert_eq!(
                get_normalized_text_length(&doc, &logger),
                get_normalized_text_content(&doc, &logger).chars().count()
            );
        }
    }

    #[test]
    fn placeholder_matching_is_bounded_but_keeps_longest_labels() {
        for label in [
            "A d v e r t i s e m e n t",
            "Chargement...",
            "正在加载…",
            "Lo\u{200b}ading",
        ] {
            assert!(matches_ad_or_loading(label));
        }
        assert!(!matches_ad_or_loading("An advertisement for yesterday"));
    }
}
