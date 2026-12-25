// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

#[cfg(test)]
mod tests {
    use readable_rs::parser::*;

    use readable_rs::*;
    use serde::{Deserialize, Serialize};

    use std::collections::HashSet;
    use std::fs::File;
    use std::io::Read;
    use std::path::Path;
    use std::sync::LazyLock;
    use test_generator::test_resources;

    #[derive(Serialize, Deserialize, Debug)]
    #[serde(rename_all = "camelCase")]
    struct Metadata {
        pub title: String,
        #[serde(default)]
        pub byline: Option<String>,
        #[serde(default)]
        pub dir: Option<String>,
        #[serde(default)]
        pub lang: Option<String>,
        #[serde(default)]
        pub site_name: Option<String>,
        #[serde(default)]
        pub excerpt: Option<String>,
        #[serde(default)]
        pub published_time: Option<String>,
    }

    const TEST_TEXTURE_DIR: &str = "./";

    fn collapse_whitespace(input: &str) -> String {
        static SPACES: LazyLock<regex::Regex> =
            LazyLock::new(|| regex::Regex::new(r"\s+").unwrap());
        SPACES.replace_all(input, " ").trim().to_string()
    }

    // The prose comparison ignores whitespace-only subtrees. Compare media and
    // table structure independently, including elements inside textless wrappers.
    fn content_structure(root: &NodeRef, expected: bool) -> Vec<(String, Vec<Option<String>>)> {
        root.select("img, picture, picture > source, iframe, video, video > source, audio[src], audio > source, object, embed, svg, math, figure, figcaption, table, caption, tr, td, th, hr, br, meta[itemprop][content]")
            .unwrap()
            // Some references include empty placeholders after a widget was removed.
            .filter(|e| e.as_node().element_name() != Some("figure") || e.as_node().first_element_child().is_some() || !e.text_contents().trim().is_empty())
            .map(|element| {
                let node = element.as_node();
                let tag = node.element_name().unwrap();
                let attributes: &[&str] = match tag {
                    "img" => &["src", "srcset", "alt"],
                    "source" => &["src", "srcset", "type"],
                    "iframe" | "audio" | "embed" => &["src"],
                    "video" => &["src", "poster"],
                    "object" => &["data"],
                    "td" | "th" => &["rowspan", "colspan", "scope", "headers", "id"],
                    "meta" => &["itemprop", "content"],
                    "br" | "hr" => &["id"],
                    _ => &[],
                };
                let values = attributes.iter().map(|&name| {
                    // Some reference HTML leaves the real URL in data-src.
                    // Require the extractor to make it usable without JavaScript.
                    if expected && tag == "img" && name == "src" {
                        node.attr_value(name).or_else(|| node.attr_value("data-src"))
                    } else {
                        node.attr_value(name)
                    }
                }).collect();
                (tag.to_owned(), values)
            })
            .collect()
    }

    // Reference pages may already have broken links. Require every working
    // local destination in the reference to survive in the result.
    fn linked_targets(root: &NodeRef) -> HashSet<String> {
        let ids: HashSet<_> = root
            .select("[id], a[name]")
            .unwrap()
            .flat_map(|n| [n.as_node().attr_value("id"), n.as_node().attr_value("name")])
            .flatten()
            .collect();
        root.select("a[href^='#']")
            .unwrap()
            .filter_map(|n| {
                let href = n.as_node().attr_value("href")?;
                let id = href.strip_prefix('#')?;
                (!id.is_empty()
                    && ids.contains(id)
                    && n.as_node().attr_value("id").as_deref() != Some(id))
                .then(|| id.to_owned())
            })
            .collect()
    }

    fn figure_contents(root: &NodeRef) -> Vec<(String, usize)> {
        root.select("figure")
            .unwrap()
            .filter_map(|f| {
                let caption = f.as_node().select_first("figcaption").ok()?;
                let images = f.as_node().select("img, svg, video").unwrap().count();
                // Indentation between the caption and a separate credit varies.
                let text = caption
                    .as_node()
                    .descendants()
                    .filter_map(|n| n.as_text().map(|t| collapse_whitespace(&t.borrow())))
                    .filter(|s| !s.is_empty())
                    .collect::<Vec<_>>()
                    .join(" ");
                Some((text, images))
            })
            .collect()
    }

    fn equal_trees(expected: &NodeRef, actual: &NodeRef) -> bool {
        let mut stack: Vec<(NodeRef, NodeRef, String)> =
            vec![(expected.clone(), actual.clone(), "root".to_string())];

        let summarize = |n: &NodeRef| {
            if let Some(name) = n.element_name() {
                name.to_string()
            } else if n.as_text().is_some() {
                let t = n.text_contents();
                let t = t.trim().chars().take(30).collect::<String>();
                format!("text:{}", t)
            } else if n.as_comment().is_some() {
                "comment".to_string()
            } else {
                "node".to_string()
            }
        };

        while let Some((expected_node, actual_node, path)) = stack.pop() {
            if expected_node.element_name() != actual_node.element_name() {
                println!(
                    "Failed: element names don't match at {}: {:#?}\n\n{:#?}",
                    path,
                    expected_node.element_name(),
                    actual_node.element_name()
                );
                return false;
            }

            match (expected_node.as_element(), actual_node.as_element()) {
                (Some(l), Some(r)) => {
                    if l.attributes.borrow().map != r.attributes.borrow().map {
                        println!(
                            "Failed: attributes don't match at {}: Expected: {:#?}\n\nActual:{:#?}",
                            path,
                            l.attributes.borrow().map,
                            r.attributes.borrow().map
                        );
                        return false;
                    }
                }
                (Some(_), None) | (None, Some(_)) => {
                    println!(
                        "Failed: node types don't match at {}: {:#?}\n\nActual:{:#?}",
                        path, expected_node, actual_node
                    );
                    return false;
                }
                (None, None) => (),
            }

            match (expected_node.as_text(), actual_node.as_text()) {
                (Some(_), Some(_)) => {
                    let expected_text = collapse_whitespace(&expected_node.text_contents());
                    let actual_text = collapse_whitespace(&actual_node.text_contents());
                    if expected_text != actual_text {
                        println!(
                            "Failed: text nodes doesn't match at {}: Expected: {} \n\n Actual: {}",
                            path, expected_text, actual_text
                        );
                        return false;
                    }
                    continue;
                }
                (Some(_), None) | (None, Some(_)) => {
                    println!(
                        "Failed: node types don't match at {}: {:#?}\n\nActual:{:#?}",
                        path, expected_node, actual_node
                    );
                    return false;
                }
                (None, None) => (),
            }

            let expected_children = expected_node
                .children()
                .filter(|n| n.as_comment().is_none())
                .filter(|n| !n.text_contents().trim().is_empty())
                .collect::<Vec<_>>();
            let actual_children = actual_node
                .children()
                .filter(|n| n.as_comment().is_none())
                .filter(|n| !n.text_contents().trim().is_empty())
                .collect::<Vec<_>>();
            if expected_children.len() != actual_children.len() {
                let expected_names = expected_children.iter().map(&summarize).collect::<Vec<_>>();
                let actual_names = actual_children.iter().map(&summarize).collect::<Vec<_>>();
                println!(
                    "Failed: child counts don't match at {}: {:#?} vs {:#?}\nExpected: {:?}\nActual: {:?}",
                    path,
                    expected_children.len(),
                    actual_children.len(),
                    expected_names,
                    actual_names
                );
                return false;
            }

            for (i, expected_child_node) in expected_children.iter().enumerate() {
                let actual_child_node = actual_children.get(i).unwrap();
                let child_path = format!("{}/{}", path, i);
                stack.push((
                    expected_child_node.clone(),
                    actual_child_node.clone(),
                    child_path,
                ));
            }
        }

        true
    }

    fn document_root(node: &NodeRef) -> NodeRef {
        if let Ok(html) = node.select_first("html") {
            return html.as_node().clone();
        }
        if let Some(child) = node.first_child() {
            return child;
        }
        node.clone()
    }

    fn remove_comment_nodes(node: &NodeRef) {
        let descendants: Vec<_> = node.descendants().collect();
        for n in descendants {
            if n.as_comment().is_some() {
                n.detach();
            }
        }
    }

    pub fn html_contents_are_equal(expected: &str, actual: &str) -> bool {
        let e_norm = parse_html(expected);
        let a_norm = parse_html(actual);
        remove_comment_nodes(&e_norm);
        remove_comment_nodes(&a_norm);

        let e_root = document_root(&e_norm);
        let a_root = document_root(&a_norm);
        let expected_links = linked_targets(&e_root);
        let actual_links = linked_targets(&a_root);
        assert!(
            expected_links.is_subset(&actual_links),
            "Lost link targets {:?}",
            expected_links.difference(&actual_links).collect::<Vec<_>>()
        );
        assert_eq!(figure_contents(&e_root), figure_contents(&a_root));
        // Indentation and blank lines in code are significant, even when
        // highlighting splits the source into individual spans.
        let code_blocks = |root: &NodeRef| {
            root.select("pre")
                .unwrap()
                .map(|code| {
                    (
                        code.text_contents(),
                        code.as_node().select("br").unwrap().count(),
                    )
                })
                .collect::<Vec<_>>()
        };
        assert_eq!(code_blocks(&e_root), code_blocks(&a_root));
        let expected_structure = content_structure(&e_root, true);
        let actual_structure = content_structure(&a_root, false);
        for (index, (expected, actual)) in
            expected_structure.iter().zip(&actual_structure).enumerate()
        {
            assert_eq!(
                expected, actual,
                "Media or table structure at index {index}"
            );
        }
        assert_eq!(
            expected_structure.len(),
            actual_structure.len(),
            "Media or table element count"
        );
        equal_trees(&e_root, &a_root)
    }

    fn test(resource: &str) {
        let source = get_source_from_dir(resource);
        let mut options = ExtractOptions {
            keep_classes: false,
            ..Default::default()
        };

        options.classes_to_preserve.insert(String::from("caption"));
        let result = extract(source.as_str(), "http://fakehost/test/page.html", options);
        let metadata = get_expected_metadata_from_dir(resource);
        assert_eq!(result.title, metadata.title);
        assert_eq!(result.by_line, metadata.byline.unwrap_or_default());
        assert_eq!(result.dir, metadata.dir.unwrap_or_default());
        if let Some(lang) = metadata.lang {
            assert_eq!(result.lang, lang);
        }
        assert_eq!(result.sitename, metadata.site_name.unwrap_or_default());
        assert_eq!(result.excerpt, metadata.excerpt.unwrap_or_default());
        assert_eq!(
            result.published_time,
            metadata.published_time.unwrap_or_default()
        );
        let content = result.content.unwrap().inner_html();
        let expected = get_expected_from_dir(resource);
        let equal = html_contents_are_equal(expected.as_str(), content.as_str());

        assert!(equal);
    }

    fn get_file_content(file_path: &str) -> String {
        let path = Path::new(file_path);
        let mut content = String::new();
        let mut file = File::open(path).unwrap();
        file.read_to_string(&mut content).unwrap();
        content
    }

    fn get_source_from_dir(dir: &str) -> String {
        let fil_path = format!("{}{}/source.html", TEST_TEXTURE_DIR, dir);
        get_file_content(fil_path.as_str())
    }

    fn get_expected_metadata_from_dir(dir: &str) -> Metadata {
        let fil_path = format!("{}{}/expected-metadata.json", TEST_TEXTURE_DIR, dir);
        let metadata_string = get_file_content(fil_path.as_str());
        let metadata: Metadata = serde_json::from_str(metadata_string.as_str()).unwrap();
        metadata
    }

    fn get_expected_from_dir(dir: &str) -> String {
        let fil_path = format!("{}{}/expected.html", TEST_TEXTURE_DIR, dir);
        let html = get_file_content(fil_path.as_str());
        let document = parse_html(html.as_str());
        let body = document.select_first("body").unwrap();
        body.as_node().inner_html()
    }

    #[test_resources("./test_textures/*")]
    fn run(resource: &str) {
        if resource.ends_with("DS_Store") {
            return;
        }
        test(resource);
    }

    #[test]
    fn debug_this() {
        let resource = match std::env::var("READABILITY_DEBUG_RESOURCE") {
            Ok(value) => value,
            Err(_) => return,
        };
        let source = get_source_from_dir(resource.as_str());
        let mut options = ExtractOptions {
            keep_classes: false,
            ..Default::default()
        };
        options.classes_to_preserve.insert(String::from("caption"));
        let result = extract(source.as_str(), "http://fakehost/test/page.html", options);
        let actual = result.content.unwrap().inner_html();
        let expected = get_expected_from_dir(resource.as_str());
        std::fs::write("/tmp/readability-expected.html", expected.as_bytes()).unwrap();
        std::fs::write("/tmp/readability-actual.html", actual.as_bytes()).unwrap();
        println!("Wrote /tmp/readability-expected.html and /tmp/readability-actual.html");
    }
}

#[cfg(test)]
mod heading_hierarchy {
    use readable_rs::*;

    const PAGE: &str = r#"<html><head><title>The page</title></head><body><article>
        <p>An opening paragraph, long enough for this page to be read as an article with some content in it.</p>
        <h1>1. A section</h1>
        <p>A paragraph of the section, long enough for the page to be read as an article with content.</p>
        <h2>1.1 A sub-section</h2>
        <p>A paragraph of the sub-section, long enough for the page to be read as an article with content.</p>
        <h3>A detail</h3>
        <p>A paragraph of the detail, long enough for the page to be read as an article with some content.</p>
        <h1>2. Another section</h1>
        <p>A paragraph of the other section, long enough for the page to be read as an article with content.</p>
    </article></body></html>"#;

    fn headings(options: ExtractOptions) -> Vec<(String, String)> {
        let content = extract(PAGE, "http://fakehost/page.html", options)
            .content
            .unwrap();
        content
            .select("h1, h2, h3, h4, h5, h6")
            .unwrap()
            .map(|heading| {
                (
                    heading.name.local.to_string(),
                    heading.as_node().text_contents().trim().to_string(),
                )
            })
            .collect()
    }

    fn named(headings: &[(&str, &str)]) -> Vec<(String, String)> {
        headings
            .iter()
            .map(|(tag, text)| (tag.to_string(), text.to_string()))
            .collect()
    }

    #[test]
    fn the_reference_behaviour_puts_a_section_on_the_level_of_its_sub_sections() {
        assert_eq!(
            headings(ExtractOptions::default()),
            named(&[
                ("h2", "1. A section"),
                ("h2", "1.1 A sub-section"),
                ("h3", "A detail"),
                ("h2", "2. Another section"),
            ])
        );
    }

    #[test]
    fn keeping_the_hierarchy_moves_the_sub_sections_down_with_their_section() {
        let options = ExtractOptions {
            keep_heading_hierarchy: true,
            ..ExtractOptions::default()
        };
        assert_eq!(
            headings(options),
            named(&[
                ("h2", "1. A section"),
                ("h3", "1.1 A sub-section"),
                ("h4", "A detail"),
                ("h2", "2. Another section"),
            ])
        );
    }
}

#[cfg(test)]
mod page_details {
    use readable_rs::*;

    const PROSE: &str = "This paragraph is long enough, with commas, for the page to be read as an article, which is what it is.";

    fn page(head: &str, html_attributes: &str, extra: &str) -> String {
        format!(
            "<html {}><head><title>The Article</title>{}</head><body><article><h1>The Article</h1><p>{}</p><p>{}</p>{}<p>{}</p></article></body></html>",
            html_attributes, head, PROSE, PROSE, extra, PROSE
        )
    }

    #[test]
    fn aquascope_source_survives_as_literal_code() {
        let embed = r#"<div class="aquascope-embed" data-code="&quot;fn main() {&#92;n    let s = &amp;&#92;&quot;&lt;img&gt;&#92;&quot;;&#92;n}&quot;" data-responses="{}"> </div>"#;
        let html = page("", "", embed);
        let content = extract(&html, "https://example.com/", ExtractOptions::default())
            .content
            .unwrap();
        let code = content.select_first("pre > code").unwrap();
        assert_eq!(
            code.as_node().text_contents(),
            "fn main() {\n    let s = &\"<img>\";\n}"
        );
        assert!(content.select_first("img, [data-responses]").is_err());
    }

    #[test]
    fn rendered_aquascope_uses_the_full_source_instead_of_editor_and_diagram_text() {
        let html = page(
            "",
            "",
            r#"
            <div class="example aquascope" id="borrow" data-code="&quot;fn main() {\n    let s = &amp;\&quot;&lt;img&gt;\&quot;;\n}&quot;" data-responses="{}">
                <div class="cm-editor">
                    <div class="hidden-line cm-line">fn main() {</div>
                    <div class="cm-line">let s = <span class="step-marker">L1</span></div>
                </div>
                <div class="memory stack"><table><tr><td>diagram cell</td></tr></table></div>
            </div>
            "#,
        );
        let content = extract(&html, "https://example.com/", ExtractOptions::default())
            .content
            .unwrap();
        let code = content.select_first("pre#borrow > code").unwrap();
        assert_eq!(
            code.as_node().text_contents(),
            "fn main() {\n    let s = &\"<img>\";\n}"
        );
        assert_eq!(content.select("pre").unwrap().count(), 1);
        assert!(
            content
                .select_first("img, table, [data-code], [data-responses]")
                .is_err()
        );
        assert!(!content.text_contents().contains("L1"));
    }

    #[test]
    fn aquascope_leaves_fallback_content_intact_and_respects_visibility() {
        let html = page(
            "",
            "",
            r#"
            <div class="aquascope-embed" data-code="invalid"></div>
            <div class="aquascope-embed" data-code='"hidden"' hidden></div>
            <div class="aquascope" data-code="invalid"><pre>fallback</pre></div>
            <div class="aquascope" data-code='"  "'><pre>blank source</pre></div>
            <div class="aquascope" data-code='42'><pre>non-string source</pre></div>
            <div class="aquascope" data-code='"hidden"' aria-hidden="true"><span>L1</span></div>
            <div data-code='"unrelated"'></div>
            <div class="aquascope-embed" data-code='"duplicate"'><pre><code>existing</code></pre></div>
        "#,
        );
        let content = extract(&html, "https://example.com/", ExtractOptions::default())
            .content
            .unwrap();
        let blocks: Vec<_> = content
            .select("pre")
            .unwrap()
            .map(|node| node.as_node().text_contents())
            .collect();
        assert_eq!(
            blocks,
            ["fallback", "blank source", "non-string source", "existing"]
        );
    }

    #[test]
    fn words_in_neighbouring_inline_elements_stay_apart() {
        let html = page(
            "",
            "",
            "<p><span>General</span> <span>15.3</span> <em>Coding</em> <b>17.9</b></p>",
        );
        let product = extract(
            &html,
            "http://fakehost/page.html",
            ExtractOptions::default(),
        );
        let text = product.content.unwrap().text_contents();
        assert!(text.contains("General 15.3 Coding 17.9"), "{}", text);
    }

    #[test]
    fn json_ld_with_line_breaks_in_its_strings_is_read() {
        let json_ld = "<script type=\"application/ld+json\">{\"@context\": \"http://schema.org\", \"@type\": \"Article\",
            \"headline\": \"The Article\", \"datePublished\": \"2019-09-02T12:59:44Z\",
            \"author\": {\"@type\": \"Person\", \"name\": \"Rui Peres\"},
            \"description\": \"A description that goes on
to the next line\"}</script>";
        let html = page(
            json_ld,
            "",
            "<div class=\"author\">By Rui Peres · Sep 2 2019 · Article (30 mins)</div>",
        );
        let product = extract(
            &html,
            "http://fakehost/page.html",
            ExtractOptions::default(),
        );
        assert_eq!(product.by_line, "Rui Peres");
        assert_eq!(product.published_time, "2019-09-02T12:59:44Z");
        assert_eq!(
            product.excerpt,
            "A description that goes on to the next line"
        );
    }

    #[test]
    fn a_json_ld_author_given_by_reference_is_named_by_the_node_it_references() {
        let json_ld = "<script type=\"application/ld+json\">{\"@context\": \"https://schema.org\", \"@type\": \"BlogPosting\",
            \"headline\": \"The Article\", \"author\": {\"@id\": \"https://fakehost/#author\"}}</script>
            <script type=\"application/ld+json\">{\"@context\": \"https://schema.org\", \"@type\": \"Person\",
            \"@id\": \"https://fakehost/#author\", \"name\": \"Xu Yang\"}</script>";
        let html = page(
            json_ld,
            "",
            "<div class=\"byline\"><span class=\"avatar\" aria-hidden=\"true\">X</span><a class=\"author\" rel=\"author\">Xu Yang</a></div>",
        );
        let product = extract(
            &html,
            "http://fakehost/page.html",
            ExtractOptions::default(),
        );
        assert_eq!(product.by_line, "Xu Yang");
    }

    #[test]
    fn the_language_the_page_declares_is_reported() {
        let html = page("", "lang=\"pt-BR\"", "");
        assert_eq!(
            extract(
                &html,
                "http://fakehost/page.html",
                ExtractOptions::default()
            )
            .lang,
            "pt-BR"
        );
        assert_eq!(
            extract(
                &page("", "", ""),
                "http://fakehost/page.html",
                ExtractOptions::default()
            )
            .lang,
            ""
        );
    }
}
