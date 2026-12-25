// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

//! Offline image selection.
use crate::parser::{NodeExt, NodeRef, new_html_element};
use crate::utils::apply;
use std::ops::Range;

/// How to reduce responsive images for output without a browser.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum ImageSelection {
    /// Preserve picture, source, sizes and srcset for the browser.
    #[default]
    Browser,
    /// Prefer the fallback src, then the first valid candidate. Used by EPUB mode.
    Static,
    /// Pick the largest declared width or density.
    HighestQuality,
    /// Pick the largest width at or below this many pixels, or the smallest
    /// width if all exceed it. With densities alone, pick the highest density.
    FitWidth(u32),
}

/// URL byte ranges allow resolution without reformatting separators. A comma
/// inside a URL (including a data URL) is not a descriptor separator.
pub(crate) fn candidates(set: &str) -> impl Iterator<Item = (Range<usize>, &str)> {
    let mut rest = set;
    std::iter::from_fn(move || {
        rest = rest.trim_start_matches(|c: char| c == ',' || c.is_ascii_whitespace());
        if rest.is_empty() {
            return None;
        }
        let start = set.len() - rest.len();
        let end = rest
            .find(|c: char| c.is_ascii_whitespace())
            .unwrap_or(rest.len());
        let token = &rest[..end];
        rest = &rest[end..];
        let url = token.trim_end_matches(',');
        let descriptor = if token.len() != url.len() {
            ""
        } else {
            let (desc, tail) = rest.split_once(',').unwrap_or((rest, ""));
            rest = tail;
            desc.trim_ascii()
        };
        Some((start..start + url.len(), descriptor))
    })
}

fn source(node: &NodeRef, mode: ImageSelection) -> Option<String> {
    let set = node.attr_value("srcset")?;
    let limit = if let ImageSelection::FitWidth(w) = mode {
        w
    } else {
        u32::MAX
    };
    let mut width = None;
    let mut density = None;
    for (range, descriptor) in candidates(&set) {
        let url = &set[range];
        if let Some(w) = descriptor
            .strip_suffix('w')
            .and_then(|w| w.parse::<u32>().ok())
            .filter(|w| *w > 0)
        {
            // Prefer widths in budget, ascending. Rank oversized ones in reverse.
            let rank = if w <= limit {
                (true, w)
            } else {
                (false, u32::MAX - w)
            };
            if width.is_none_or(|(best, _)| rank > best) {
                width = Some((rank, url));
            }
        } else {
            let scale = if descriptor.is_empty() {
                1.0
            } else {
                let Some(scale) = descriptor
                    .strip_suffix('x')
                    .and_then(|x| x.parse::<f64>().ok())
                    .filter(|x| x.is_finite() && *x > 0.0)
                else {
                    continue;
                };
                scale
            };
            if density.is_none_or(|(best, _)| scale > best) {
                density = Some((scale, url));
            }
        }
        if mode == ImageSelection::Static {
            return Some(url.to_owned());
        }
    }
    width
        .map(|(_, url)| url)
        .or_else(|| density.map(|(_, url)| url))
        .map(str::to_owned)
}

/// Reduce responsive images in place after extraction. Leave EPUB mode off
/// to keep candidates available until this call. Prefer the fallback image's
/// own set, then an unconditional picture source. Media queries are not
/// evaluated and no network requests are made.
pub fn select_image_sources(root: &NodeRef, mode: ImageSelection) {
    if mode == ImageSelection::Browser {
        return;
    }
    apply(root, &["picture"], |picture, _| {
        if picture.select_first("img").is_err() {
            picture.append(new_html_element("img"));
        }
    });
    apply(root, &["img"], |image, _| {
        let picture = image
            .parent()
            .filter(|n| n.element_name() == Some("picture"));
        let fallback = image
            .attr_value("src")
            .filter(|s| !s.trim().is_empty() && !s.trim().eq_ignore_ascii_case("null"));
        let picture_source = |selector| {
            picture
                .as_ref()?
                .select(selector)
                .unwrap()
                .find_map(|s| source(s.as_node(), mode))
        };
        let pick = || source(image, mode).or_else(|| picture_source("source:not([media])"));
        let src = if mode == ImageSelection::Static {
            fallback.or_else(pick)
        } else {
            pick().or(fallback)
        }
        .or_else(|| picture_source("source[media]"));
        if let Some(picture) = picture {
            if let Some(id) = picture.attr_value("id") {
                let target = new_html_element("span");
                target
                    .as_element()
                    .unwrap()
                    .attributes
                    .borrow_mut()
                    .insert("id", id);
                picture.insert_before(target);
            }
            picture.insert_before(image.clone());
            picture.detach();
        }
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
