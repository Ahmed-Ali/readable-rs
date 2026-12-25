// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

use super::*;

/// Resolve a `<base href>` value against the document URI.  If
/// `base_path` is empty the document URI is returned unchanged.
pub fn resolve_base_uri(doc_uri: &str, base_path: &str) -> String {
    if base_path.is_empty() {
        return doc_uri.to_string();
    }
    if let Ok(parsed_url) = url::Url::parse(doc_uri)
        && let Ok(base) = parsed_url.join(base_path)
    {
        return base.to_string();
    }
    base_path.to_string()
}

/// Convert a potentially-relative URI to an absolute one using the
/// document URI and an optional `<base href>` path.  Bare hash links
/// (`#…`) are left as-is when they resolve to the same document.
pub fn to_absolute_uri(uri: &str, doc_uri: &str, base_path: &str) -> String {
    // Leave hash links alone if the base_path is empty
    // or if it not a relative uri
    let uri = uri.trim();
    // Normalize legacy Windows drive separators in absolute file URLs.
    if uri
        .get(..8)
        .is_some_and(|prefix| prefix.eq_ignore_ascii_case("file:///"))
        && uri.as_bytes().get(8).is_some_and(u8::is_ascii_alphabetic)
        && uri.get(9..11) == Some("|/")
    {
        return uri.replacen('|', ":", 1);
    }
    if let Ok(parsed) = url::Url::parse(uri) {
        return parsed.into();
    }
    if base_path.is_empty() && uri.starts_with('#') {
        return String::from(uri);
    }
    let base_uri = resolve_base_uri(doc_uri, base_path);
    if base_uri == doc_uri && uri.starts_with('#') {
        return String::from(uri);
    }

    if let Ok(parsed_url) = url::Url::parse(base_uri.as_str())
        && let Ok(parsed_url) = parsed_url.join(uri)
    {
        return parsed_url.into();
    }

    uri.to_string()
}

/// Resolve each URL in a `srcset` attribute against the document base.
fn resolve_srcset(srcset: &str, doc_uri: &str, base_path: &str) -> String {
    let mut output = String::with_capacity(srcset.len());
    let mut last = 0;
    for (range, _) in crate::images::candidates(srcset) {
        output.push_str(&srcset[last..range.start]);
        last = range.end;
        output.push_str(&to_absolute_uri(&srcset[range], doc_uri, base_path));
    }
    output.push_str(&srcset[last..]);
    output
}

/// Rewrite all relative URLs in `<a>`, `<img>`, `<picture>`, `<figure>`,
/// `<video>`, `<audio>`, and `<source>` elements under `node` to absolute
/// URLs using `doc_uri` and the optional `<base href>` path.
///
/// Special handling for `<a>` links:
/// * `javascript:` hrefs → the `<a>` is replaced by a `<span>` (attributes
///   like `id` / `name` are preserved if present).
/// * Hash links that point to the element's own `id` → same replacement,
///   because the anchor target is preserved as a `<span id>`.
/// * All other hrefs (relative or absolute) → resolved normally.
pub fn replace_relative_urls_with_absolute(node: &NodeRef, doc_uri: &str, base_path: &str) {
    for link in select_descendants(node, "a") {
        if let Some(href) = link.attr_value("href") {
            let replace_link = |link: &NodeRef, preserve_attrs: bool| {
                let mut child_count = 0usize;
                let mut single_text_child = false;
                for child in link.children() {
                    child_count += 1;
                    single_text_child = child_count == 1 && child.as_text().is_some();
                }

                if !preserve_attrs && child_count == 1 && single_text_child {
                    let text_node = NodeRef::new_text(link.text_contents());
                    link.insert_before(text_node);
                    link.detach();
                    return;
                }

                let container = new_html_element("span");
                if preserve_attrs
                    && let (Some(src), Some(dst)) = (link.as_element(), container.as_element())
                {
                    for (attr_name, attr) in src.attributes.borrow().map.clone() {
                        if attr_name.local.to_string() == "href" {
                            continue;
                        }
                        dst.attributes
                            .borrow_mut()
                            .insert(attr_name.local.to_string(), attr.value.clone());
                    }
                }
                while let Some(child) = link.first_child() {
                    container.append(child);
                }
                link.insert_before(container);
                link.detach();
            };

            if href.starts_with("javascript:") {
                // Match Readability.js behavior for javascript: links.
                let preserve_attrs =
                    link.attr_value("id").is_some() || link.attr_value("name").is_some();
                replace_link(&link, preserve_attrs);
                continue;
            }

            if href.starts_with('#') {
                if let Some(id) = link.attr_value("id")
                    && href == format!("#{}", id)
                {
                    replace_link(&link, true);
                    continue;
                }
                let absolute = to_absolute_uri(href.as_str(), doc_uri, base_path);
                if let Some(e) = link.as_element() {
                    e.attributes.borrow_mut().insert("href", absolute);
                }
                continue;
            }
            let absolute = to_absolute_uri(href.as_str(), doc_uri, base_path);
            if let Some(e) = link.as_element() {
                e.attributes.borrow_mut().insert("href", absolute);
            }
        }
    }

    for quote in select_descendants(node, "blockquote[cite], q[cite], del[cite], ins[cite]") {
        if let Some(value) = quote.attr_value("cite").filter(|v| !v.trim().is_empty()) {
            quote
                .as_element()
                .unwrap()
                .attributes
                .borrow_mut()
                .insert("cite", to_absolute_uri(&value, doc_uri, base_path));
        }
    }
    for media in select_descendants(node, "img,picture,figure,video,audio,source") {
        if let Some(src) = media
            .attr_value("src")
            .filter(|s| !s.trim().is_empty() && !s.trim().eq_ignore_ascii_case("null"))
        {
            let absolute = to_absolute_uri(src.as_str(), doc_uri, base_path);
            if let Some(e) = media.as_element() {
                e.attributes.borrow_mut().insert("src", absolute);
            }
        }
        if let Some(poster) = media.attr_value("poster") {
            let absolute = to_absolute_uri(poster.as_str(), doc_uri, base_path);
            if let Some(e) = media.as_element() {
                e.attributes.borrow_mut().insert("poster", absolute);
            }
        }
        if let Some(srcset) = media.attr_value("srcset") {
            let absolute = resolve_srcset(srcset.as_str(), doc_uri, base_path);
            if let Some(e) = media.as_element() {
                e.attributes.borrow_mut().insert("srcset", absolute);
            }
        }
    }
}
