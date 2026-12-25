// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

//! Recovery of lazy images, noscript fallbacks and embedded media.

use crate::parser::{NodeExt, NodeRef, new_html_element, parse_html};
use crate::utils::*;

/// A textless page needs an actual media resource or graphic to be useful.
/// Run this after lazy source promotion and embed filtering.
pub fn has_usable_media(root: &NodeRef) -> bool {
    root.select("img, picture source, video, video source, audio, audio source, iframe, object, embed, svg, math")
        .unwrap()
        .any(|media| {
            let node = media.as_node();
            let has_value = |name| node.attr_value(name).is_some_and(|v| {
                !v.trim().is_empty() && !v.trim().eq_ignore_ascii_case("null")
            });
            match node.element_name() {
                Some("svg" | "math") => node.first_element_child().is_some(),
                Some("object") => has_value("data"),
                Some("img" | "source") => has_value("src") || has_value("srcset"),
                Some("video") => has_value("src") || has_value("poster"),
                _ => has_value("src"),
            }
        })
}

/// Promote explicitly named lazy sources even for extensionless URLs. Only
/// use filename matching when a site stores images under other data keys.
pub fn fix_lazy_images(node: &NodeRef) {
    apply(node, &["img", "picture", "figure", "source"], |n, tag| {
        let existing = |name: &str| {
            n.attr_value(name)
                .filter(|s| !s.trim().is_empty() && s.trim() != "null")
        };
        let src = existing("src");
        let placeholder = src.as_deref().is_some_and(|url| {
            B64_DATA_URL.captures(url).is_some_and(|c| {
                !c[1].eq_ignore_ascii_case("image/svg+xml") && url.len() - c[0].len() < 133
            })
        });
        let lazy = n
            .attr_value("class")
            .is_some_and(|c| c.to_lowercase().contains("lazy"));
        if !placeholder && !lazy && src.is_some() && existing("data-srcset").is_none() {
            return;
        }
        let mut image = existing("data-src");
        let mut sources = existing("data-srcset");
        // A single URL with no descriptor is also usable as a fallback src.
        if tag != "source"
            && image.is_none()
            && sources.as_ref().is_some_and(|s| SRC_EXTENSION.is_match(s))
        {
            image = sources.take();
        }
        if image.is_none() && sources.is_none() && existing("srcset").is_none() {
            for (name, attr) in &n.as_element().unwrap().attributes.borrow().map {
                if !(name.local.starts_with("data-") || &*name.local == "itemid")
                    || name.local.starts_with("data-old-")
                {
                    continue;
                }
                if SRCSET_EXTENSION.is_match(&attr.value) {
                    sources = Some(attr.value.clone());
                } else if SRC_EXTENSION.is_match(&attr.value) {
                    image = Some(attr.value.clone());
                }
            }
        }
        if image.is_none() && sources.is_none() {
            return;
        }
        let target = if tag == "figure" {
            if n.select_first("img, picture").is_ok() {
                return;
            }
            let img = new_html_element("img");
            n.append(img.clone());
            img
        } else {
            n.clone()
        };
        let mut attrs = target.as_element().unwrap().attributes.borrow_mut();
        if placeholder {
            attrs.remove("src");
        }
        if let Some(url) = image
            && (src.is_none() || lazy || placeholder)
        {
            attrs.insert("src", url);
        }
        if let Some(set) = sources
            && (lazy || !attrs.contains("srcset"))
        {
            attrs.insert("srcset", set);
        }
    });
}

fn is_single_image(node: &NodeRef) -> bool {
    let mut current = node.clone();
    loop {
        if current.element_name() == Some("img") {
            return true;
        }
        let children = current.element_children();
        if children.len() != 1 || !current.text_contents().trim().is_empty() {
            return false;
        }
        current = children[0].clone();
    }
}

/// Replace JS-dependent image placeholders with their `<noscript>` fallbacks.
///
/// Two passes are performed:
/// 1. Any `<img>` that has no recognised image attribute (`src`, `srcset`,
///    `data-src`, `data-srcset`, or an attribute whose value looks like an
///    image URL) is removed entirely.
/// 2. Each `<noscript>` that contains exactly one image is parsed; if the
///    preceding sibling is also a single-image wrapper the placeholder is
///    replaced with the noscript image, inheriting any `src`/`srcset` from
///    the old placeholder under a `data-old-*` key.
pub fn unwrap_noscript_images(doc: &NodeRef) {
    remove_nodes(doc, "img", |node, _| {
        !node
            .as_element()
            .unwrap()
            .attributes
            .borrow()
            .map
            .iter()
            .any(|(name, attr)| {
                matches!(
                    name.local.as_ref(),
                    "src" | "srcset" | "data-src" | "data-srcset"
                ) || IMAGE_EXTENSION.is_match(&attr.value)
            })
    });

    let noscripts = select_descendants(doc, "noscript");
    for noscript in noscripts {
        // With scripting enabled html5ever exposes the fallback as raw text.
        // Parse it separately and accept only a single image.
        let inner = noscript.text_contents();
        if !inner.contains('<') {
            continue;
        }
        let tmp = parse_html(&inner);
        if !tmp
            .select_first("body")
            .is_ok_and(|b| is_single_image(b.as_node()))
        {
            continue;
        }
        let Ok(new_img) = tmp.select_first("img[src], img[srcset]") else {
            continue;
        };

        let Some(previous) = noscript.previous_element_sibling().filter(is_single_image) else {
            continue;
        };
        let Ok(old_img) = previous.select_first("img") else {
            continue;
        };
        {
            let old = old_img.attributes.borrow();
            let mut new = new_img.attributes.borrow_mut();
            for name in ["src", "srcset", "alt"] {
                let Some(value) = old.get(name).filter(|s| !s.is_empty()) else {
                    continue;
                };
                match new.get(name) {
                    Some(current) if current != value && name != "alt" => {
                        new.insert(format!("data-old-{name}"), value.to_owned());
                    }
                    None => {
                        new.insert(name, value.to_owned());
                    }
                    _ => {}
                }
            }
        }
        previous.insert_after(new_img.as_node().clone());
        previous.detach();
    }
}

/// Return `true` if `node` (an `<embed>`, `<object>`, or `<iframe>`) looks
/// like an embedded video from a known provider (YouTube, Vimeo, Dailymotion,
/// etc.).  Such embeds are preserved even though they would otherwise be
/// stripped as non-content.
pub fn is_possibly_useful_video_node(node: &NodeRef, tag: &str) -> bool {
    // Check the resource itself. An unrelated attribute mentioning a provider
    // must not cause an arbitrary frame to survive cleanup.
    let attr = match tag {
        "embed" | "iframe" => "src",
        "object" => "data",
        _ => return false,
    };
    if node.attr_value("srcdoc").is_some() {
        return false;
    }
    let Some(src) = node.attr_value(attr) else {
        return false;
    };
    let src = src.trim();
    let url = if src.starts_with("//") {
        url::Url::parse(&format!("https:{src}"))
    } else {
        url::Url::parse(src)
    };
    let Ok(url) = url else {
        return false;
    };
    let Some(host) = url.host_str() else {
        return false;
    };
    matches!(url.scheme(), "https" | "http")
        && matches!(
            host.strip_prefix("www.").unwrap_or(host),
            "youtube.com"
                | "youtube-nocookie.com"
                | "player.vimeo.com"
                | "dailymotion.com"
                | "v.qq.com"
                | "bilibili.com"
                | "live.bilibili.com"
                | "archive.org"
                | "upload.wikimedia.org"
                | "player.twitch.tv"
        )
}

/// Reduce responsive images to a single source for static EPUB readers.
pub fn prepare_epub_media(root: &NodeRef) {
    fn first_candidate(node: &NodeRef) -> Option<String> {
        let set = node.attr_value("srcset")?;
        let url = set.split_ascii_whitespace().next()?.trim_end_matches(',');
        (!url.is_empty()).then(|| url.to_owned())
    }

    apply(root, &["picture"], |picture, _| {
        let image = picture
            .select_first("img")
            .ok()
            .map(|i| i.as_node().clone())
            .unwrap_or_else(|| new_html_element("img"));
        if image.attr_value("src").is_none()
            && image.attr_value("srcset").is_none()
            && let Some(src) = picture
                .select("source")
                .unwrap()
                .find_map(|s| first_candidate(s.as_node()))
        {
            image
                .as_element()
                .unwrap()
                .attributes
                .borrow_mut()
                .insert("src", src);
        }
        picture.insert_before(image);
        picture.detach();
    });
    apply(root, &["img"], |image, _| {
        let src = image
            .attr_value("src")
            .filter(|s| !s.trim().is_empty())
            .or_else(|| first_candidate(image));
        if let Some(src) = src {
            let mut attrs = image.as_element().unwrap().attributes.borrow_mut();
            attrs.insert("src", src);
            for name in ["sizes", "srcset", "loading", "data-src", "data-srcset"] {
                attrs.remove(name);
            }
        } else {
            if let Some(alt) = image.attr_value("alt") {
                image.insert_before(NodeRef::new_text(alt));
            }
            image.detach();
        }
    });
}
