// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

use crate::parser::{NodeExt, NodeRef};
use crate::utils::{get_next_node, text_similarity};
use regex::Regex;
use std::sync::LazyLock;

pub static BY_LINE_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(?i)byline|author|dateline|writtenby|p-author").unwrap());

fn is_possibly_valid_by_line(node: &NodeRef) -> bool {
    let txt = node.text_contents().trim().to_string();
    !txt.is_empty() && txt.chars().count() < 100
}

pub fn get_article_by_line(node: &NodeRef, matching_str: &str) -> Option<String> {
    let rel = node.attr_value("rel");
    let itemprop = node.attr_value("itemprop");
    let rel_is_auth = rel.unwrap_or_default() == "author";
    let itemprop_is_auth = itemprop.unwrap_or_default().contains("author");
    let regex_match = BY_LINE_REGEX.is_match(matching_str);
    if (rel_is_auth || itemprop_is_auth || regex_match) && is_possibly_valid_by_line(node) {
        let end_marker = get_next_node(node, true);
        let mut next = get_next_node(node, false);
        let mut itemprop_name_node: Option<NodeRef> = None;
        while next.is_some() && next != end_marker {
            let n = next.clone().unwrap();
            if let Some(itemprop) = n.attr_value("itemprop")
                && itemprop.contains("name")
            {
                itemprop_name_node = Some(n);
                break;
            }
            next = get_next_node(&n, false);
        }
        let byline_node = itemprop_name_node.unwrap_or_else(|| node.clone());
        return Some(byline_node.text_contents().trim().to_string());
    }

    None
}

pub fn header_duplicates_title(node: &NodeRef, article_title: &str) -> bool {
    if node.element_name() != Some("h1") && node.element_name() != Some("h2") {
        return false;
    }
    let heading = node.text_contents().trim().to_string();
    if heading.is_empty() || article_title.trim().is_empty() {
        return false;
    }
    text_similarity(article_title, heading.as_str()) > 0.75
}

/// Check inline visibility, respecting declaration order and !important.
fn hidden_by_style(style: &str) -> bool {
    let mut display = None;
    let mut visibility = None;
    for declaration in style.split(';') {
        let Some((key, value)) = declaration.split_once(':') else {
            continue;
        };
        let (slot, hidden_value) = if key.trim().eq_ignore_ascii_case("display") {
            (&mut display, "none")
        } else if key.trim().eq_ignore_ascii_case("visibility") {
            (&mut visibility, "hidden")
        } else {
            continue;
        };
        let (value, important) = match value.rsplit_once('!') {
            Some((v, suffix)) if suffix.trim().eq_ignore_ascii_case("important") => (v, true),
            _ => (value, false),
        };
        if important || !matches!(slot, Some((_, true))) {
            *slot = Some((value.trim().eq_ignore_ascii_case(hidden_value), important));
        }
    }
    matches!(display, Some((true, _))) || matches!(visibility, Some((true, _)))
}

pub fn is_probably_hidden(n: &NodeRef) -> bool {
    n.attr_value("hidden").is_some()
        || (n
            .attr_value("aria-hidden")
            .is_some_and(|v| v.trim().eq_ignore_ascii_case("true"))
            && !n
                .attr_value("class")
                .is_some_and(|c| c.contains("fallback-image")))
        || n.attr_value("style")
            .is_some_and(|style| hidden_by_style(&style))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::parse_html;

    #[test]
    fn test_is_probably_hidden() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div>
<p hidden id="hidden_p">This is meant to be hidden</p>
<p aria-hidden="true" id="hidden_p2">This is meant to be hidden</p>
<p style="display:none" id="hidden_p3">This is meant to be hidden</p>
<p style="display:block" aria-hidden="false" id="non_hidden">This is meant to be hidden</p>
</div>
</body>
</html>"###;

        let doc = parse_html(TEST_INPUT);
        let hidden_p = doc.select_first("#hidden_p").unwrap();
        let hidden_p2 = doc.select_first("#hidden_p2").unwrap();
        let hidden_p3 = doc.select_first("#hidden_p3").unwrap();
        let none_hidden = doc.select_first("#non_hidden").unwrap();
        assert!(is_probably_hidden(hidden_p.as_node()));
        assert!(is_probably_hidden(hidden_p2.as_node()));
        assert!(is_probably_hidden(hidden_p3.as_node()));
        assert!(!is_probably_hidden(none_hidden.as_node()));
    }

    #[test]
    fn test_is_probably_hidden_with_display_none() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>

</head>
<body>
<div id="hide" style="display:none">Foo bar</div>
</body>
</html>"###;
        let document = parse_html(TEST_INPUT);
        let n = document.select_first("#hide").unwrap().as_node().clone();
        assert!(is_probably_hidden(&n));
    }

    #[test]
    fn test_is_probably_hidden_with_hidden_attribute() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div id="hide" hidden>Foo bar</div>
</body>
</html>"###;
        let document = parse_html(TEST_INPUT);
        let n = document.select_first("#hide").unwrap().as_node().clone();
        assert!(is_probably_hidden(&n));
    }

    #[test]
    fn test_is_probably_hidden_with_aria_hidden_is_true() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div id="hide" aria-hidden=true>Foo bar</div>
</body>
</html>"###;
        let document = parse_html(TEST_INPUT);
        let n = document.select_first("#hide").unwrap().as_node().clone();
        assert!(is_probably_hidden(&n));
    }

    #[test]
    fn test_is_probably_visible_with_aria_hidden_is_false() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div id="hide" aria-hidden=false>Foo bar</div>
</body>
</html>"###;
        let document = parse_html(TEST_INPUT);
        let n = document.select_first("#hide").unwrap().as_node().clone();
        assert!(!is_probably_hidden(&n));
    }
    #[test]
    fn test_is_probably_hidden_with_hide_attrs() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div id="visible_div">Foo bar</div>
</body>
</html>"###;
        let document = parse_html(TEST_INPUT);
        let n = document
            .select_first("#visible_div")
            .unwrap()
            .as_node()
            .clone();
        assert!(!is_probably_hidden(&n));
    }
}
