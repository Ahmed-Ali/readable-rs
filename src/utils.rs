// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

mod text;
mod urls;
use crate::logging::logger::*;
use crate::logging::logging_defs::*;
use crate::parser::{NodeExt, NodeRef, new_html_element};
pub use text::*;
pub use urls::replace_relative_urls_with_absolute;
#[cfg(test)]
use urls::to_absolute_uri;

use regex::Regex;
use std::collections::HashSet;
use std::sync::LazyLock;

/// HTML phrasing-content tag names per the [HTML spec](https://html.spec.whatwg.org/multipage/dom.html#phrasing-content).
pub static PHRASING_ELEMENTS: LazyLock<HashSet<&'static str>> = LazyLock::new(|| {
    HashSet::from([
        "abbr", "audio", "b", "bdo", "br", "button", "cite", "code", "data", "datalist", "dfn",
        "em", "embed", "i", "img", "input", "kbd", "label", "mark", "math", "meter", "noscript",
        "object", "output", "progress", "q", "ruby", "samp", "script", "select", "s", "small",
        "span", "u", "bdi", "time", "strong", "sub", "sup", "textarea", "var", "wbr",
    ])
});

/// HTML attributes that are purely presentational and are stripped during
/// the cleanup phase.
pub static PRESENTATIONAL_ATTRIBUTES: LazyLock<Vec<&'static str>> = LazyLock::new(|| {
    vec![
        "align",
        "background",
        "bgcolor",
        "border",
        "cellpadding",
        "cellspacing",
        "frame",
        "hspace",
        "rules",
        "style",
        "valign",
        "vspace",
    ]
});

/// Element tags that historically accepted (now-deprecated) `width`/`height`
/// attributes.  Those attributes are stripped when such elements are renamed.
pub static DEPRECATED_SIZE_ATTRIBUTE_ELEMS: LazyLock<HashSet<&'static str>> =
    LazyLock::new(|| HashSet::from(["table", "th", "td", "hr", "pre"]));

/// Void (self-closing) HTML elements — they have no closing tag and therefore
/// no children.  Used to avoid treating empty void elements as "empty nodes"
/// that should be pruned.
pub static SELF_CLOSING_TAGS: LazyLock<HashSet<&'static str>> = LazyLock::new(|| {
    HashSet::from([
        "area", "base", "br", "col", "embed", "hr", "img", "input", "link", "param", "source",
        "track", "wbr",
    ])
});

/// Matches a string that ends with a non-whitespace character (i.e. has
/// visible content).
pub static HAS_CONTENT: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\S$").unwrap());

/// Class / id tokens that suggest a node is *content* (article body, blog
/// post, etc.).
pub static POSITIVE_CLASSES_AND_IDS: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
        r"(?i)article|body|content|entry|hentry|h-entry|main|page|pagination|post|text|blog|story",
    )
    .unwrap()
});
/// Class / id tokens that suggest a node is *non-content* (ads, sidebars,
/// navigation, footers, etc.).
pub static NEGATIVE_CLASSES_AND_IDS: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"(?i)-ad-|hidden|^hid$| hid$| hid |^hid |banner|combx|comment|com-|contact|footer|gdpr|masthead|media|meta|outbrain|promo|related|scroll|share|shoutbox|sidebar|skyscraper|sponsor|shopping|tags|widget").unwrap()
});
pub static SHARE_ELEMENTS_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(?i)(\b|_)(share|sharedaddy)(\b|_)").unwrap());
pub static UNLIKELY_CANDIDATES_REGEX: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"(?i)-ad-|ai2html|banner|breadcrumbs|combx|comment|community|cover-wrap|disqus|extra|footer|gdpr|header|legends|menu|related|remark|replies|rss|shoutbox|sidebar|skyscraper|social|sponsor|supplemental|ad-break|agegate|pagination|pager|popup|yom-remote").unwrap()
});
pub static MAYBE_A_CANDIDATE: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"(?i)and|article|body|column|content|main|mathjax|shadow").unwrap()
});
pub static TOKENIZE_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"[^\p{L}\p{M}\p{N}]+").unwrap());
pub static B64_DATA_URL: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(?i)^data:\s*([^\s;,]+)\s*;\s*base64\s*,").unwrap());
pub static COMMA_REGEX: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"\u002C|\u060C|\uFE50|\uFE10|\uFE11|\u2E41|\u2E34|\u2E32|\u3001|\uFF0C").unwrap()
});
pub static UNESCAPE_NAMED_ENTITIES: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"&(?:quot|amp|apos|lt|gt);").unwrap());
pub static UNESCAPE_NUMERIC_ENTITIES: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"&#(?:x([0-9a-fA-F]+)|([0-9]+));").unwrap());
pub static IMAGE_EXTENSION: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(?i)\.(jpg|jpeg|png|webp|avif)").unwrap());
pub static SRCSET_EXTENSION: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(?i)\.(jpg|jpeg|png|webp|avif)\s+\d").unwrap());
pub static SRC_EXTENSION: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(?i)^\s*\S+\.(jpg|jpeg|png|webp|avif)\S*\s*$").unwrap());
pub static SENTENCE_END: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"[.。！？؟।]( |$)").unwrap());
pub static CDATA_STRIP: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"<!\[CDATA\[|\]\]>").unwrap());
pub static UNLIKELY_ROLES: LazyLock<HashSet<&'static str>> = LazyLock::new(|| {
    HashSet::from([
        "menu",
        "menubar",
        "complementary",
        "navigation",
        "alert",
        "alertdialog",
        "dialog",
    ])
});

/// HTML attributes that can serve as anchor targets.  Nodes carrying any of
/// these are kept as placeholders even when otherwise empty.
pub const REFERENCING_ATTRIBUTES: &[&str] = &["id", "name"];

/// Sentinel value meaning "walk all the way to the root" when passed as
/// `max_depth` to ancestor-lookup helpers.
pub const DEFAULT_MAX_ANCESTORS_DEPTH: i16 = 0;

/// Default depth limit for ancestor lookups that are used as quick
/// heuristic checks (e.g. "is this node inside a `<table>`?").
pub const DEFAULT_MAX_ANCESTORS_LOOKUP_DEPTH: i16 = 3;

/// Join two optional strings with a separator, omitting the separator when
/// either side is `None`.
///
/// ```rust
/// use readable_rs::shared_utils::*; // for illustration; concat_optionals is internal
/// // concat_optionals(Some("a".into()), Some("b".into()), " ") == "a b"
/// // concat_optionals(None,            Some("b".into()), " ") == "b"
/// // concat_optionals(Some("a".into()), None,            " ") == "a"
/// // concat_optionals(None,            None,            " ") == ""
/// ```
pub fn concat_optionals(l: Option<String>, r: Option<String>, sep: &str) -> String {
    match (l, r) {
        (Some(l), Some(r)) => format!("{}{}{}", l, sep, r),
        (Some(l), None) => l,
        (None, Some(r)) => r,
        (None, None) => String::new(),
    }
}

/// Detach every descendant of `node` that matches the CSS `selector`.
pub fn remove_tags_with_selector(node: &NodeRef, selector: &str) {
    for n in select_descendants(node, selector) {
        n.detach();
    }
}

/// Return all descendants of `node` that match `selector`, excluding `node`
/// itself.  An invalid selector returns an empty `Vec` rather than panicking.
pub fn select_descendants(node: &NodeRef, selector: &str) -> Vec<NodeRef> {
    // Most cleanup passes request a single lowercase HTML tag.
    if !selector.is_empty()
        && selector
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
    {
        return node
            .descendants()
            .filter(|n| n.element_name() == Some(selector))
            .collect();
    }
    match node.select(selector) {
        Ok(iter) => iter
            .filter_map(|e| {
                let n = e.as_node();
                if n == node { None } else { Some(n.clone()) }
            })
            .collect(),
        Err(_) => vec![],
    }
}

/// Remove all HTML comment nodes (`<!-- … -->`) from the subtree rooted at
/// `node`.
pub fn remove_comment_nodes(node: &NodeRef) {
    let descendants: Vec<_> = node.descendants().collect();
    for n in descendants {
        if n.as_comment().is_some() {
            n.detach();
        }
    }
}

/// Undo the `<div data-readability-p-wrap>` wrappers that were inserted
/// earlier to group inline content.  A wrapper is removed (its children
/// are spliced in place) when it is the only element child of its parent
/// and the parent has no non-whitespace text of its own.
pub fn cleanup_readability_p_wrappers(root: &NodeRef) {
    let mut divs = vec![];
    if let Ok(iter) = root.select("div") {
        for d in iter {
            divs.push(d.as_node().clone());
        }
    }

    for div in divs.into_iter().rev() {
        if div.attr_value("data-readability-p-wrap").is_none() {
            continue;
        }

        let parent = match div.parent() {
            Some(p) => p,
            None => {
                if let Some(e) = div.as_element() {
                    e.attributes.borrow_mut().remove("data-readability-p-wrap");
                }
                continue;
            }
        };

        let mut parent_has_text = false;
        for child in parent.children() {
            if child.as_text().is_some() && !child.text_contents().trim().is_empty() {
                parent_has_text = true;
                break;
            }
        }

        let parent_elements = parent.element_children();
        let should_unwrap = !parent_has_text && parent_elements.len() == 1;

        if should_unwrap {
            let children: Vec<_> = div.children().collect();
            for child in children {
                child.detach();
                div.insert_before(child);
            }
            div.detach();
        } else if let Some(e) = div.as_element() {
            e.attributes.borrow_mut().remove("data-readability-p-wrap");
        }
    }
}

/// Returns true if the element has no meaningful content: no text, no images,
/// and the only child elements (if any) are <br> or <hr>.
pub fn is_element_without_content(node: &NodeRef) -> bool {
    if node.as_element().is_none() {
        return false;
    }
    if node
        .descendants()
        .any(|n| n.as_text().is_some_and(|t| !t.borrow().trim().is_empty()))
    {
        return false;
    }
    if !select_descendants(node, "img").is_empty() {
        return false;
    }
    let children = node.element_children();
    if children.is_empty() {
        return true;
    }
    let brs = select_descendants(node, "br").len();
    let hrs = select_descendants(node, "hr").len();
    children.len() == brs + hrs
}

/// Flatten redundant single-child `<div>` / `<section>` wrappers.
///
/// Two cases are handled:
/// * The element is completely empty → it is removed.
/// * The element's only child is itself a `<div>` or `<section>` → the
///   wrapper's attributes are merged onto the child and the wrapper is
///   replaced by the child.
///
/// Nodes whose `id` starts with `"readability"` are left untouched so
/// that the algorithm's own marker elements survive.
pub fn simplify_nested_elements(article_content: &NodeRef) {
    let mut node = Some(article_content.clone());
    while let Some(current) = node {
        let mut next = get_next_node(&current, false);
        if current.parent().is_some()
            && let Some(name) = current.element_name()
        {
            let name = name.to_lowercase();
            let id_is_readability = current
                .attr_value("id")
                .map(|id| id.starts_with("readability"))
                .unwrap_or(false);
            if (name == "div" || name == "section") && !id_is_readability {
                if is_element_without_content(&current) {
                    next = remove_and_get_next(&current);
                    node = next;
                    continue;
                }
                if (contains_single_tag_in_element(&current, "div")
                    || contains_single_tag_in_element(&current, "section"))
                    && let Some(child) = current.element_children().first().cloned()
                {
                    if let (Some(parent_e), Some(child_e)) =
                        (current.as_element(), child.as_element())
                    {
                        for (attr_name, attr) in parent_e.attributes.borrow().map.clone() {
                            child_e
                                .attributes
                                .borrow_mut()
                                .insert(attr_name.local.to_string(), attr.value.clone());
                        }
                    }
                    current.insert_before(child.clone());
                    current.detach();
                    node = Some(child);
                    continue;
                }
            }
        }
        node = next;
    }
}

/// Depth-first DOM iterator step.  Returns the next element node in a
/// depth-first traversal.
///
/// * `ignore_self_and_children = false` – descend into `node`'s children
///   first (normal DFS step).
/// * `ignore_self_and_children = true` – skip `node` and its subtree
///   entirely; useful when `node` is about to be detached.
///
/// Returns `None` when the end of the tree is reached.
pub fn get_next_node(node: &NodeRef, ignore_self_and_children: bool) -> Option<NodeRef> {
    // First check for kids if those aren't being ignored
    let first_child = node.first_element_child();
    if !ignore_self_and_children && first_child.is_some() {
        return first_child;
    }
    // Then for siblings...
    if let Some(next_sibling) = node.next_element_sibling() {
        return Some(next_sibling);
    }

    // And finally, move up the parent chain *and* find a sibling
    // (because this is depth-first traversal, we will have already
    // seen the parent nodes themselves).
    let mut current = node.parent();
    while let Some(p) = current {
        if let Some(sibling) = p.next_element_sibling() {
            return Some(sibling);
        }
        current = p.parent();
    }
    None
}

/// Detach `node` from the tree and return the next node in DFS order
/// (equivalent to `get_next_node(node, true)` followed by `node.detach()`).
pub fn remove_and_get_next(node: &NodeRef) -> Option<NodeRef> {
    let next = get_next_node(node, true);
    node.detach();
    next
}

/// Build the string used for class/id regex matching: the node's `class`
/// and `id` attributes joined by a space.
pub fn match_string_for_node(node: &NodeRef) -> String {
    concat_optionals(node.attr_value("class"), node.attr_value("id"), " ")
}

/// Walk the subtree rooted at `node` in DFS order and detach every
/// descendant for which `predicate(node, class_id_string)` returns `true`.
pub fn remove_matched_nodes<F>(node: &NodeRef, predicate: F)
where
    F: Fn(&NodeRef, &str) -> bool,
{
    let end_of_search_marker = get_next_node(node, true);
    let mut next = get_next_node(node, false);
    while next.is_some() && next != end_of_search_marker {
        let n = next.clone().unwrap();
        let match_str = match_string_for_node(&n);
        if predicate(&n, match_str.as_str()) {
            next = remove_and_get_next(&n);
        } else {
            next = get_next_node(&n, false);
        }
    }
}

/// Advance through the sibling list starting at `node` until an element
/// node or a non-whitespace text node is found.  Returns `None` at the end
/// of the sibling list.
pub fn next_element(node: Option<NodeRef>) -> Option<NodeRef> {
    let mut next = node;
    while let Some(ref n) = next {
        if n.as_element().is_some() || !n.text_contents().trim().is_empty() {
            break;
        }
        next = n.next_sibling();
    }
    next
}

/// Replace every descendant element matching `selector` with a copy that
/// has tag name `new_tag_name`, preserving attributes and children.
pub fn rename_tags_with_selector(node: &NodeRef, selector: &str, new_tag_name: &str) {
    for n in select_descendants(node, selector) {
        n.clone().clone_and_rename_element(new_tag_name);
    }
}

/// Return `true` if `node` is a whitespace-only text node or a `<br>`.
pub fn is_whitespace_node(node: &NodeRef) -> bool {
    (node.as_text().is_some() && node.text_contents().trim().is_empty())
        || node.element_name() == Some("br")
}

/// Drop layout whitespace while retaining a break's fragment target in place.
/// Moving the ID onto adjacent content could overwrite another target.
pub fn remove_spacing_node(node: &NodeRef) {
    if node.element_name() == Some("br")
        && let Some(id) = node.attr_value("id").filter(|id| !id.is_empty())
    {
        let target = new_html_element("a");
        target
            .as_element()
            .unwrap()
            .attributes
            .borrow_mut()
            .insert("id", id);
        node.insert_before(target);
    }
    node.detach();
}

/// Media may carry the entire meaning of a paragraph or figure.
pub fn has_media(node: &NodeRef) -> bool {
    node.select_first("img[src], img[srcset], picture source[srcset], iframe, video, audio, object, embed, svg, math").is_ok()
}

/// Keep table geometry and the interior of graphics, even without text.
pub fn is_empty_node(node: &NodeRef) -> bool {
    let Some(name) = node.element_name() else {
        return false;
    };
    // Body microdata describes the surrounding entity. Never retain document
    // directives such as refresh as a side effect of keeping these properties.
    if name == "meta" {
        return node.attr_value("itemprop").is_none()
            || node.attr_value("content").is_none()
            || node.attr_value("http-equiv").is_some()
            || node.attr_value("charset").is_some()
            || node.attr_value("name").is_some();
    }
    if SELF_CLOSING_TAGS.contains(name)
        || matches!(
            name,
            "td" | "th" | "tr" | "thead" | "tbody" | "tfoot" | "colgroup" | "figcaption"
        )
        || is_phrasing_content(node)
        || REFERENCING_ATTRIBUTES
            .iter()
            .any(|attr| node.attr_value(attr).is_some())
        || node
            .ancestors()
            .any(|n| matches!(n.element_name(), Some("svg" | "math" | "pre")))
    {
        return false;
    }
    !node
        .descendants()
        .any(|n| n.as_text().is_some_and(|t| !t.borrow().trim().is_empty()))
        && !has_media(node)
        && node.select_first("td, th, a[id]:empty").is_err()
}

/// Return `true` if `node` is [phrasing content](https://html.spec.whatwg.org/multipage/dom.html#phrasing-content)
/// per the HTML spec.  Text nodes, elements in [`PHRASING_ELEMENTS`], and
/// `<a>` / `<del>` / `<ins>` whose *entire* child list is also phrasing
/// content all qualify.
pub fn is_phrasing_content(node: &NodeRef) -> bool {
    if node.as_text().is_some() {
        return true;
    }

    if let Some(name) = node.element_name()
        && PHRASING_ELEMENTS.contains(name)
    {
        return true;
    }
    (node.element_name() == Some("a")
        || node.element_name() == Some("del")
        || node.element_name() == Some("ins"))
        && test_all_siblings(node.first_child(), is_phrasing_content)
}

/// Return `true` if every sibling starting at `node` (inclusive) satisfies
/// `test_func`.  An empty sibling list (i.e. `node = None`) vacuously
/// returns `true`.
pub fn test_all_siblings<F>(node: Option<NodeRef>, test_func: F) -> bool
where
    F: Fn(&NodeRef) -> bool,
{
    let mut next = node;
    while next.is_some() {
        let n = next.clone().unwrap();
        if !test_func(&n) {
            return false;
        }
        next = n.next_sibling();
    }
    true
}

/// Move every child node of `from` (in order) to be the last children of
/// `to`.  After the call, `from` has no children.
pub fn move_children(from: &NodeRef, to: &NodeRef) {
    let mut child = from.first_child();
    while child.is_some() {
        let child_unwraped = child.clone().unwrap();
        child = child_unwraped.next_sibling();
        to.append(child_unwraped);
    }
}

/// Return `true` if at least one descendant of `node` matching `sel`
/// satisfies `test_func`.
pub fn test_any_node_by_selector<F>(node: &NodeRef, sel: &str, test_func: F) -> bool
where
    F: Fn(&NodeRef) -> bool,
{
    for n in select_descendants(node, sel) {
        if test_func(&n) {
            return true;
        }
    }
    false
}

/// Returns true if the passed node contains only single
/// node that matches the tag_name, false otherwise
pub fn contains_single_tag_in_element(node: &NodeRef, tag_name: &str) -> bool {
    let mut elements = vec![];
    let mut non_elements = vec![];
    for c in node.children() {
        if c.as_element().is_some() {
            elements.push(c);
        } else {
            non_elements.push(c);
        }
    }
    // There should be exactly 1 element child with given tag
    if elements.len() != 1 || elements.first().unwrap().element_name() != Some(tag_name) {
        return false;
    }

    // And there should be no text nodes with real content
    for c in non_elements {
        if HAS_CONTENT.is_match(c.text_contents().as_str()) {
            return false;
        }
    }

    true
}

/// Return `true` if any ancestor of `node` (up to `max_depth` levels)
/// has tag name `ancestor_tag_name`.  Pass `0` for `max_depth` to search
/// all the way to the root.
pub fn has_ancestor_tag(node: &NodeRef, ancestor_tag_name: &str, max_depth: i16) -> bool {
    has_ancestor_tag_with_predicate(node, ancestor_tag_name, max_depth, |_| true)
}

/// Like [`has_ancestor_tag`], but the matching ancestor must also satisfy
/// `predicate`.  Useful for checking properties on the ancestor (e.g.
/// whether a `<table>` ancestor has been classified as a data table).
pub fn has_ancestor_tag_with_predicate<F>(
    node: &NodeRef,
    ancestor_tag_name: &str,
    max_depth: i16,
    predicate: F,
) -> bool
where
    F: Fn(&NodeRef) -> bool,
{
    let mut depth = 0;
    let mut node = node.clone();
    while let Some(p) = node.parent() {
        depth += 1;
        if max_depth > 0 && depth > max_depth {
            return false;
        }
        if p.element_name() == Some(ancestor_tag_name) && predicate(&p) {
            return true;
        }
        node = p;
    }
    false
}

/// Walk up the parent chain from `node` and collect ancestors into a `Vec`
/// (nearest ancestor first).  Stop after `max_depth` levels; pass `0` to
/// collect all ancestors up to the root.
pub fn get_node_ancestors(node: &NodeRef, max_depth: i16) -> Vec<NodeRef> {
    let mut ancestors = vec![];
    let mut depth = 1;
    let mut current = node.parent();
    while let Some(p) = current {
        ancestors.push(p.clone());
        if max_depth > 0 && depth == max_depth {
            break;
        }
        depth += 1;
        current = p.parent();
    }
    ancestors
}

fn get_class_and_id_attr_weight(attr_value: &str) -> i64 {
    let mut weight = 0;
    if NEGATIVE_CLASSES_AND_IDS.is_match(attr_value) {
        weight -= 25;
    }

    if POSITIVE_CLASSES_AND_IDS.is_match(attr_value) {
        weight += 25;
    }

    weight
}

/// Score a node's `class` and `id` attributes against the positive and
/// negative word-lists.  Each attribute contributes +25 (positive match)
/// or −25 (negative match); the two are summed.
pub fn get_class_and_id_weight(node: &NodeRef) -> i64 {
    let mut weight = 0;
    if let Some(class_name) = node.attr_value("class") {
        weight += get_class_and_id_attr_weight(class_name.as_str())
    }

    if let Some(tag_id) = node.attr_value("id") {
        weight += get_class_and_id_attr_weight(tag_id.as_str())
    }

    weight
}

/// Returns true if the passed node has at least one child with name matches
/// any of the names in the look_up_tag_names
pub fn node_contains_any_tag_of(node: &NodeRef, look_up_tag_names: &[&str]) -> bool {
    for tag in look_up_tag_names {
        if !select_descendants(node, tag).is_empty() {
            return true;
        }
    }
    false
}

/// Decide whether to skip this subtree independently of whether a
/// subsequent node exists in the traversal.
pub fn is_unlikely_candidate(node: &NodeRef, matching_str: &str) -> bool {
    if node
        .attr_value("role")
        .is_some_and(|role| UNLIKELY_ROLES.contains(role.as_str()))
    {
        return true;
    }
    // A heading is never a container of page chrome, whatever its class says:
    // sites name their in-article headings "header-anchor" and the like.
    // Headings that do belong to chrome go with the block they sit in, and
    // `clean_headers` still drops one whose own class weighs against it.
    let is_heading = matches!(
        node.element_name(),
        Some("h1") | Some("h2") | Some("h3") | Some("h4") | Some("h5") | Some("h6")
    );
    !is_heading
        && UNLIKELY_CANDIDATES_REGEX.is_match(matching_str)
        && !MAYBE_A_CANDIDATE.is_match(matching_str)
        && !has_ancestor_tag(node, "table", DEFAULT_MAX_ANCESTORS_LOOKUP_DEPTH)
        && !has_ancestor_tag(node, "code", DEFAULT_MAX_ANCESTORS_LOOKUP_DEPTH)
        && node.element_name() != Some("body")
        && node.element_name() != Some("a")
}

/// Detach every descendant of `container` with tag `tag_name` for which
/// `condition(node, tag_name)` returns `true`.  Iteration is done in
/// reverse document order so that detaching a node does not invalidate
/// the remaining iterator.
pub fn remove_nodes<F>(container: &NodeRef, tag_name: &str, condition: F)
where
    F: Fn(&NodeRef, &str) -> bool,
{
    for node in select_descendants(container, tag_name).into_iter().rev() {
        if condition(&node, tag_name) {
            node.detach();
        }
    }
}

/// Count the number of whitespace-delimited tokens in `text`.
///
/// # Examples
///
/// ```rust
/// use readable_rs::shared_utils::word_count;
///
/// assert_eq!(word_count("Hello World      Another word"), 4);
/// assert_eq!(word_count(""), 0);
/// assert_eq!(word_count("   "), 0);
/// ```
pub fn word_count(text: &str) -> usize {
    text.split_whitespace().count()
}

/// Apply `func(node, selector)` to every descendant of `root_node` that
/// matches any selector in `selectors`.  Each selector's matches are
/// visited in reverse document order (safe for detach).  Invalid CSS
/// selectors are silently skipped.
///
/// # Examples
///
/// ```rust
/// use std::cell::Cell;
/// use readable_rs::parser::parse_html;
/// use readable_rs::shared_utils::apply;
///
/// let doc = parse_html("<div><p>one</p><p>two</p></div>");
/// let count = Cell::new(0usize);
/// apply(&doc, &["p"], |_node, _sel| { count.set(count.get() + 1); });
/// assert_eq!(count.get(), 2);
/// ```
pub fn apply<F>(root_node: &NodeRef, selectors: &[&str], func: F)
where
    F: Fn(&NodeRef, &str),
{
    for s in selectors {
        for n in select_descendants(root_node, s).into_iter().rev() {
            func(&n, s);
        }
    }
}

/// Shared test helper: count elements matching a CSS selector in a document.
#[cfg(test)]
pub(crate) fn count_elements(doc: &NodeRef, tag_name: &str) -> usize {
    doc.select(tag_name).unwrap().count()
}

#[cfg(test)]
mod tests {
    use crate::parser::parse_html;
    use crate::utils::*;

    #[test]
    fn test_normalize_text_nodes_keeps_whitespace_nested_in_pre() {
        // A highlighter wraps the lines of a code block in spans; their line
        // breaks are as much code as the ones directly under <pre>
        let doc = crate::parser::parse_html(concat!(
            "<div><p>some   <b>prose</b>\n text</p>",
            "<pre><code><span class=\"boring\">fn main() {\n</span>    let a = 1;\n",
            "<span class=\"boring\">\n</span><span class=\"boring\">}\n</span></code></pre></div>",
        ));
        normalize_text_nodes(&doc);
        let pre = doc.select_first("pre").unwrap();
        assert_eq!(
            pre.as_node().text_contents(),
            "fn main() {\n    let a = 1;\n\n}\n"
        );
        let p = doc.select_first("p").unwrap();
        assert_eq!(p.as_node().text_contents(), "some prose text");
    }

    #[test]
    fn test_strip_unlikely_keeps_headings() {
        // "header" marks page chrome on a container, but sites also put it on
        // the headings inside an article (Substack: "header-anchor-post")
        let doc = crate::parser::parse_html(concat!(
            "<div><h2 class=\"header-anchor-post\">1. A section</h2>",
            "<div class=\"header-anchor-post\">chrome</div></div>",
        ));
        let heading = doc.select_first("h2").unwrap();
        assert!(!is_unlikely_candidate(
            heading.as_node(),
            "header-anchor-post "
        ));
        assert!(heading.as_node().parent().is_some());

        let chrome = doc.select_first("div.header-anchor-post").unwrap();
        assert!(is_unlikely_candidate(
            chrome.as_node(),
            "header-anchor-post "
        ));
    }

    // --- 4c: data URLs and responsive image candidates ---

    #[test]
    fn b64_data_url_matches_valid_data_uri() {
        // A well-formed data: URI with whitespace around the mime / base64 parts
        let input = "data: image/png ; base64 , iVBORw0KGgo=";
        assert!(
            B64_DATA_URL.is_match(input),
            "B64_DATA_URL should match a valid data URI; got no match on: {input:?}"
        );
        // Capture group 1 should be the mime type
        let caps = B64_DATA_URL.captures(input).unwrap();
        assert_eq!(caps.get(1).unwrap().as_str(), "image/png");
    }

    #[test]
    fn b64_data_url_does_not_match_non_data_uri() {
        assert!(!B64_DATA_URL.is_match("https://example.com/img.png"));
    }

    #[test]
    fn srcset_url_parses_single_entry() {
        let input = "https://example.com/img.png 2x";
        let (range, desc) = crate::images::candidates(input).next().unwrap();
        assert_eq!(&input[range], "https://example.com/img.png");
        assert_eq!(desc, "2x");
    }

    #[test]
    fn srcset_url_parses_multiple_entries() {
        let input = "small.jpg 480w,large.jpg 800w, data:image/png;base64,abc 1x";
        let entries: Vec<_> = crate::images::candidates(input)
            .map(|(r, d)| (&input[r], d))
            .collect();
        assert_eq!(
            entries,
            [
                ("small.jpg", "480w"),
                ("large.jpg", "800w"),
                ("data:image/png;base64,abc", "1x")
            ]
        );
    }

    // --- 4d: has_ancestor_tag_with_predicate depth check ---

    #[test]
    fn has_ancestor_tag_with_depth_3_finds_at_exactly_3() {
        // Structure: <div><section><span><p>leaf</p></span></section></div>
        // From <p>, "div" is at depth 3 (section=1, span=2 … wait, let's just be precise:
        //   parent chain of <p>: span (depth 1), section (depth 2), div (depth 3)
        let doc = parse_html("<div><section><span><p>leaf</p></span></section></div>");
        let p = doc.select_first("p").unwrap().as_node().clone();
        // depth limit = 3 should find "div"
        assert!(
            has_ancestor_tag(&p, "div", 3),
            "should find 'div' ancestor at depth 3"
        );
        // depth limit = 2 should NOT find "div"
        assert!(
            !has_ancestor_tag(&p, "div", 2),
            "should NOT find 'div' ancestor when max_depth=2"
        );
    }

    #[test]
    fn test_negative_classes_weight() {
        let negatives = "hidden|banner|combx|comment|com-|contact|footer|gdpr|masthead|media|meta|outbrain|promo|related|scroll|share|shoutbox|sidebar|skyscraper|sponsor|shopping|tags|widget".split('|').collect::<Vec<_>>();
        for n in negatives {
            let attr_value = format!("some random value {}", n);
            assert_eq!(get_class_and_id_attr_weight(attr_value.as_str()), -25);
            let attr_value = attr_value.to_uppercase();
            assert_eq!(get_class_and_id_attr_weight(attr_value.as_str()), -25);
        }

        assert_eq!(get_class_and_id_attr_weight("hid"), -25);
        assert_eq!(get_class_and_id_attr_weight("aaassaa hid"), -25);
        assert_eq!(get_class_and_id_attr_weight("aaassaa hid aaaaa"), -25);
        assert_eq!(get_class_and_id_attr_weight("hid dfsdss"), -25);

        assert_eq!(get_class_and_id_attr_weight("hId"), -25);
        assert_eq!(get_class_and_id_attr_weight("aaassaa Hid"), -25);
        assert_eq!(get_class_and_id_attr_weight("aaassaa hiD aaaaa"), -25);
        assert_eq!(get_class_and_id_attr_weight("HiD dfsdss"), -25);
    }

    #[test]
    fn test_positive_classes_weight() {
        let positives =
            "article|body|content|entry|hentry|h-entry|main|page|pagination|post|text|blog|story"
                .split('|')
                .collect::<Vec<_>>();
        for n in positives {
            let attr_value = format!("some random value {}", n);
            assert_eq!(get_class_and_id_attr_weight(attr_value.as_str()), 25);
            let attr_value = attr_value.to_uppercase();
            assert_eq!(get_class_and_id_attr_weight(attr_value.as_str()), 25);
        }
    }

    #[test]
    fn test_replace_relative_urls_with_rel_img_src_with_base() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <img src="images/img.png" />
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        replace_relative_urls_with_absolute(&doc, "http://www.example.com/world/", "..");
        let e = doc.select_first("img").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "img");
        assert_eq!(
            node.attr_value("src").unwrap(),
            "http://www.example.com/images/img.png"
        );
        assert_eq!(doc.select("img").unwrap().count(), 1);
    }

    #[test]
    fn test_replace_relative_urls_with_rel_img_src_without_base() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <img src="images/img.png" />
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        replace_relative_urls_with_absolute(&doc, "http://www.example.com/world/", "");
        let e = doc.select_first("img").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "img");
        assert_eq!(
            node.attr_value("src").unwrap(),
            "http://www.example.com/world/images/img.png"
        );
        assert_eq!(doc.select("img").unwrap().count(), 1);
    }

    #[test]
    fn test_replace_relative_urls_with_abs_img_src() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <img src="https://google.com/images/img.png" />
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        replace_relative_urls_with_absolute(&doc, "http://www.example.com/world/", "");
        let e = doc.select_first("img").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "img");
        assert_eq!(
            node.attr_value("src").unwrap(),
            "https://google.com/images/img.png"
        );
        assert_eq!(doc.select("img").unwrap().count(), 1);
    }

    #[test]
    fn test_replace_relative_urls_with_hash_link_to_self() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <a href="#self_id" id="self_id">Self ID</a>
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        assert_eq!(
            doc.select_first("#self_id")
                .unwrap()
                .as_node()
                .element_name()
                .unwrap(),
            "a"
        );
        replace_relative_urls_with_absolute(&doc, "http://www.example.com", "");
        assert_eq!(
            doc.select_first("#self_id")
                .unwrap()
                .as_node()
                .element_name()
                .unwrap(),
            "span"
        );
        assert_eq!(doc.select("a").unwrap().count(), 0);
    }

    #[test]
    fn test_replace_relative_urls_with_hash_link_to_js() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <a href="javascript:" id="js_link">JS Link</a>
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        assert_eq!(
            doc.select_first("#js_link")
                .unwrap()
                .as_node()
                .element_name()
                .unwrap(),
            "a"
        );
        replace_relative_urls_with_absolute(&doc, "http://www.example.com", "");
        assert_eq!(
            doc.select_first("#js_link")
                .unwrap()
                .as_node()
                .element_name()
                .unwrap(),
            "span"
        );
        assert_eq!(doc.select("a").unwrap().count(), 0);
    }

    #[test]
    fn test_replace_relative_urls_with_hash_link_to_other() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <a href="#sib_id" id="other_id">Self ID</a>
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        assert_eq!(
            doc.select_first("#other_id")
                .unwrap()
                .as_node()
                .element_name()
                .unwrap(),
            "a"
        );
        replace_relative_urls_with_absolute(&doc, "http://www.example.com", "");
        let e = doc.select_first("#other_id").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "a");
        assert_eq!(node.attr_value("href").unwrap(), "#sib_id");
        assert_eq!(doc.select("a").unwrap().count(), 1);
    }

    #[test]
    fn test_replace_relative_urls_with_rel_link_without_base_and_with_hash() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <a href="hello_world#hash" id="hello">Self ID</a>
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        replace_relative_urls_with_absolute(&doc, "http://www.example.com/world/", "");
        let e = doc.select_first("#hello").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "a");
        assert_eq!(
            node.attr_value("href").unwrap(),
            "http://www.example.com/world/hello_world#hash"
        );
        assert_eq!(doc.select("a").unwrap().count(), 1);
    }

    #[test]
    fn test_replace_relative_urls_with_rel_link_with_base_and_hash() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <a href="hello_world#hash" id="hello">Self ID</a>
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        replace_relative_urls_with_absolute(&doc, "http://www.example.com/world/", "../");
        let e = doc.select_first("#hello").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "a");
        assert_eq!(
            node.attr_value("href").unwrap(),
            "http://www.example.com/hello_world#hash"
        );
        assert_eq!(doc.select("a").unwrap().count(), 1);
    }

    #[test]
    fn test_replace_relative_urls_with_rel_link_with_base() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <a href="hello_world" id="hello">Self ID</a>
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        replace_relative_urls_with_absolute(&doc, "http://www.example.com/world/", "../");
        let e = doc.select_first("#hello").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "a");
        assert_eq!(
            node.attr_value("href").unwrap(),
            "http://www.example.com/hello_world"
        );
        assert_eq!(doc.select("a").unwrap().count(), 1);
    }

    #[test]
    fn test_replace_relative_urls_with_rel_link_without_base() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
        <title>Example Domain</title>
        </head>
        <body>
        <div>
        <a href="hello_world" id="hello">Self ID</a>
        </div>
        </body>
        </html>"###;

        let doc = parse_html(TEST_INPUT);
        replace_relative_urls_with_absolute(&doc, "http://www.example.com/world/", "");
        let e = doc.select_first("#hello").unwrap();
        let node = e.as_node();
        assert_eq!(node.element_name().unwrap(), "a");
        assert_eq!(
            node.attr_value("href").unwrap(),
            "http://www.example.com/world/hello_world"
        );
        assert_eq!(doc.select("a").unwrap().count(), 1);
    }

    #[test]
    fn test_word_count() {
        assert_eq!(word_count("Hello World      Another word"), 4);
        assert_eq!(word_count("Hello ."), 2);
    }

    #[test]
    fn test_apply_with_valid_selector() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div id="that_node" background="black" border="1px">
<table height="100" width="100" style="width:100%">
<tr><th>Firstname</th>
<p align="center" style="border:1px solid;">Text Here</p>
<p>Another P</p>
</tr><tr><td>Jill</td></tr>
</table>
</div>
</body>
</html>"###;
        use std::sync::atomic::{AtomicUsize, Ordering};

        let doc = parse_html(TEST_INPUT);
        let counter: AtomicUsize = AtomicUsize::new(0);
        apply(&doc, &["p", "tr"], |_, s| {
            assert!(s == "p" || s == "tr");
            counter.fetch_add(1, Ordering::Relaxed);
        });
        assert_eq!(4, counter.load(Ordering::Relaxed));
    }

    #[test]
    fn test_apply_with_invalid_selector() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div id="that_node" background="black" border="1px">
<table height="100" width="100" style="width:100%">
<tr><th>Firstname</th>
<p align="center" style="border:1px solid;">Text Here</p>
<p>Another P</p>
</tr><tr><td>Jill</td></tr>
</table>
</div>
</body>
</html>"###;
        use std::sync::atomic::{AtomicUsize, Ordering};

        let doc = parse_html(TEST_INPUT);
        let counter: AtomicUsize = AtomicUsize::new(0);
        apply(&doc, &["p", "-123"], |_, s| {
            assert!(s == "p");
            counter.fetch_add(1, Ordering::Relaxed);
        });
        assert_eq!(2, counter.load(Ordering::Relaxed));
    }

    #[test]
    fn test_resolve_url_with_normal_base_and_relative() {
        let result = to_absolute_uri("index.html", "http://example.com", "");
        assert_eq!(result, "http://example.com/index.html");
    }

    #[test]
    fn test_resolve_url_with_normal_base_as_file_url_and_relative() {
        let result = to_absolute_uri("foo/bar/index.html", "http://fakehost/test/page.html", "");
        assert_eq!(result, "http://fakehost/test/foo/bar/index.html");
    }

    #[test]
    fn test_resolve_url_with_base_trailing_slash_and_normal_relative() {
        let result = to_absolute_uri("index.html", "http://example.com/", "");
        assert_eq!(result, "http://example.com/index.html");
    }

    #[test]
    fn test_resolve_url_with_normal_base_and_relative_starting_with_slash() {
        let result = to_absolute_uri("/index.html", "http://example.com", "");
        assert_eq!(result, "http://example.com/index.html");
    }

    #[test]
    fn test_resolve_url_with_base_trailing_slash_and_relative_starting_with_slash() {
        let result = to_absolute_uri("/index.html", "http://example.com/", "");
        assert_eq!(result, "http://example.com/index.html");
    }

    #[test]
    fn test_resolve_url_with_full_url() {
        let result = to_absolute_uri("http://example.com/index.html", "http://example.com/", "");
        assert_eq!(result, "http://example.com/index.html");
    }

    #[test]
    fn test_rename_tag_with_selector_with_by_id_selector() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div>foo <p id="rename_it"><br>bar<br> <br><br>abc</p></div>
</body>
</html>"###;
        let doc = parse_html(TEST_INPUT);
        assert_eq!(count_elements(&doc, "br"), 4);
        assert_eq!(count_elements(&doc, "p"), 1);
        assert_eq!(count_elements(&doc, "div"), 1);
        let body = doc.select("body").unwrap().next().unwrap();
        let n = body.as_node();
        rename_tags_with_selector(n, "#rename_it", "div");
        assert_eq!(count_elements(&doc, "br"), 4);
        assert_eq!(count_elements(&doc, "p"), 0);
        assert_eq!(count_elements(&doc, "div"), 2);
    }

    #[test]
    fn test_rename_tag_with_selector_with_by_class_selector() {
        const TEST_INPUT: &str = r###"<!doctype html><html><head>
<title>Example Domain</title>
</head>
<body>
<div>foo <p class="rename_it"><br>bar<br> <br><br>abc</p>
<p class="rename_it">
nothing special in here
</p>
</div>
</body>
</html>"###;
        let doc = parse_html(TEST_INPUT);
        assert_eq!(count_elements(&doc, "br"), 4);
        assert_eq!(count_elements(&doc, "p"), 2);
        assert_eq!(count_elements(&doc, "div"), 1);
        let body = doc.select("body").unwrap().next().unwrap();
        let n = body.as_node();
        rename_tags_with_selector(n, ".rename_it", "div");
        assert_eq!(count_elements(&doc, "br"), 4);
        assert_eq!(count_elements(&doc, "p"), 0);
        assert_eq!(count_elements(&doc, "div"), 3);
    }

    #[test]
    fn test_link_to_itself_with_postivie_absolute_url() {
        let n = new_html_element("a");
        n.as_element()
            .unwrap()
            .attributes
            .borrow_mut()
            .insert("id", String::from("content"));
        let href = "http://www.something.com/#content";
        let doc_uri = "http://www.something.com/";
        assert!(link_to_itself(&n, href, doc_uri));
    }

    fn link_to_itself(node: &NodeRef, href: &str, doc_uri: &str) -> bool {
        if !href.starts_with('#') && !href.starts_with(doc_uri) {
            return false;
        }
        if let Some(id) = node.attr_value("id")
            && (href.is_empty()
                || id == href[1..]
                || (href.starts_with(doc_uri)
            // account for the hash
            && href.len() > doc_uri.len() + 1
            && id == href[doc_uri.len() + 1..]))
        {
            return true;
        }

        false
    }
}
