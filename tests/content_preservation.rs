// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

use readable_rs::{ExtractOptions, NodeExt, Product, extract, parser::NodeRef};

const PROSE: &str = "After the first build, the compiler stores reusable artifacts. These files let later builds skip steps that have already finished. ";

fn read(html: &str) -> Product {
    extract(html, "https://example.org/book/", ExtractOptions::default())
}

fn in_article(inner: &str) -> NodeRef {
    read(&format!(
        "<article><p>{}</p>{inner}</article>",
        PROSE.repeat(5)
    ))
    .content
    .unwrap()
}

#[test]
fn a_failed_extraction_must_not_restore_removed_content() {
    let product =
        read("<body><script>example</script><style>example</style><p hidden>example</p></body>");
    if let Some(doc) = product.content {
        assert!(doc.select_first("script, style, [hidden]").is_err());
    }
}

#[test]
fn a_short_article_should_not_repeat_its_detected_byline() {
    let product = read(&format!(
        "<article><span class='byline'>By A</span><p>{PROSE}</p></article>"
    ));
    assert_eq!(product.by_line, "By A");
    assert!(!product.content.unwrap().text_contents().contains("By A"));
}

#[test]
fn prefer_full_image_over_placeholder() {
    let doc = in_article("<img src='preview.jpg'><noscript><img src='full.jpg'></noscript>");
    let images: Vec<_> = doc
        .select("img")
        .unwrap()
        .map(|i| i.as_node().attr_value("src").unwrap())
        .collect();
    assert_eq!(images, ["https://example.org/book/full.jpg"]);
}

#[test]
fn keep_both_recognized_videos() {
    let doc = in_article(
        "<iframe src='https://www.youtube.com/embed/abc'></iframe><iframe src='https://www.youtube.com/embed/xyz'></iframe>",
    );
    assert_eq!(doc.select("iframe").unwrap().count(), 2);
}

#[test]
fn preserve_table_alignment() {
    let doc = in_article(
        "<table><tr><th>A</th><th>B</th><th>C</th></tr><tr><td>One</td><td></td><td>Three</td></tr></table>",
    );
    let row: Vec<_> = doc
        .select("td")
        .unwrap()
        .map(|c| c.as_node().text_contents())
        .collect();
    assert_eq!(row, ["One", "", "Three"]);
}

#[test]
fn preserve_space_around_underlined_words() {
    let doc = in_article("<span>One</span> <u>Two</u> <b>Three</b>");
    assert!(doc.text_contents().ends_with("One Two Three"));
}

#[test]
fn deduplicate_a_matching_chinese_title() {
    let product = read(&format!(
        "<title>解析文章</title><article><h1>解析文章</h1><p>{}</p></article>",
        PROSE.repeat(5)
    ));
    assert_eq!(product.title, "解析文章");
    assert!(product.content.unwrap().select_first("h1, h2").is_err());
}

#[test]
fn keep_setup_code_and_conclusion_with_their_prose() {
    let html = format!(
        "<article><h2>Setup</h2><pre><code>cargo build</code></pre><div class='content'><p>{0}</p><p>{0}</p></div><h2>Check the output</h2><p>Done!</p><figure><img src='output.png'><figcaption>Build log</figcaption></figure></article>",
        PROSE.repeat(3)
    );
    let doc = read(&html).content.unwrap();
    let tags: Vec<_> = doc
        .select("h2, pre, p, figure, figcaption")
        .unwrap()
        .map(|n| n.name.local.to_string())
        .collect();
    assert_eq!(
        tags,
        ["h2", "pre", "p", "p", "h2", "p", "figure", "figcaption"]
    );
}

#[test]
fn exclude_related_navigation() {
    let doc = in_article("<nav role='navigation'><a href='news'>Related news</a></nav>");
    assert!(!doc.text_contents().contains("Related news"));
}

#[test]
fn keep_code_indentation() {
    let doc = in_article("<pre><code>fn main() {\n    work();\n}</code></pre>");
    assert_eq!(
        doc.select_first("code").unwrap().text_contents(),
        "fn main() {\n    work();\n}"
    );
}

#[test]
fn empty_pages_keep_metadata_without_inventing_content() {
    let page = extract(
        "<title>Page with no article</title><body hidden><p>Not visible</p></body>",
        "https://example.org",
        ExtractOptions {
            char_threshold: 0,
            ..Default::default()
        },
    );
    assert_eq!(page.title, "Page with no article");
    assert!(page.content.is_none());
    assert!(read("").content.is_none());
    assert!(
        read("<body><script>example</script></body>")
            .content
            .is_none()
    );
}

#[test]
fn short_media_page_is_cleaned_even_without_prose() {
    let page = read(
        "<body><script>ignore</script><img data-src='/photo.avif'><p hidden>Hidden</p></body>",
    );
    let doc = page.content.unwrap();
    assert_eq!(
        doc.select_first("img")
            .unwrap()
            .as_node()
            .attr_value("src")
            .as_deref(),
        Some("https://example.org/photo.avif")
    );
    assert!(doc.select_first("script, [hidden]").is_err());
}

#[test]
fn empty_media_placeholders_are_not_articles() {
    assert!(
        read("<img src=''><video></video><audio></audio><svg></svg>")
            .content
            .is_none()
    );
    let video = read("<video><source src='clip.webm'></video>");
    assert!(video.content.unwrap().select_first("video source").is_ok());
}

#[test]
fn explicit_lazy_sources_take_precedence_and_resolve_relative_urls() {
    let doc = in_article(
        "<img data-src='/image?id=1' data-preview='thumbnail.jpg'><picture><source data-srcset='s.avif 1x, l.avif 2x'><img src='p.jpg'></picture>",
    );
    assert_eq!(
        doc.select_first("img")
            .unwrap()
            .as_node()
            .attr_value("src")
            .as_deref(),
        Some("https://example.org/image?id=1")
    );
    assert_eq!(
        doc.select_first("source")
            .unwrap()
            .as_node()
            .attr_value("srcset")
            .as_deref(),
        Some("https://example.org/book/s.avif 1x, https://example.org/book/l.avif 2x")
    );
}

#[test]
fn unrelated_noscript_markup_cannot_replace_the_preceding_image() {
    let doc =
        in_article("<img src='real.png'><noscript><img src='a.png'><img src='b.png'></noscript>");
    assert_eq!(doc.select("img").unwrap().count(), 1);
    assert_eq!(
        doc.select_first("img")
            .unwrap()
            .as_node()
            .attr_value("src")
            .as_deref(),
        Some("https://example.org/book/real.png")
    );
}

#[test]
fn protect_graphics_without_keeping_viewer_controls() {
    let doc = in_article(
        "<figure><svg><g><path d='M0 0 L1 1'/></g></svg><figcaption>Diagram</figcaption></figure><span class='lightbox'><svg aria-label='ZoomIn icon'></svg></span>",
    );
    assert_eq!(doc.select("svg").unwrap().count(), 1);
    assert!(doc.select_first("figure svg g path").is_ok());
}

#[test]
fn scoring_limit_is_inclusive_and_keeps_page_metadata() {
    let html =
        format!("<title>Two paragraphs</title><article><p>{PROSE}</p><p>{PROSE}</p></article>");
    let limit = |n| {
        extract(
            &html,
            "https://example.org",
            ExtractOptions {
                max_elements_to_parse: n,
                ..Default::default()
            },
        )
    };
    let limited = limit(1);
    assert!(limited.content.is_none());
    assert_eq!(limited.title, "Two paragraphs");
    assert!(limit(2).content.is_some());
    assert!(limit(0).content.is_some());
}

#[test]
fn epub_uses_static_images_and_removes_embeds() {
    let html = format!(
        "<article><p>{PROSE}</p><picture><source srcset='a.avif 1x'><img srcset='small.png 1x, big.png 2x' sizes='100vw' alt='Sketch'></picture><iframe src='https://www.youtube.com/embed/xyz'></iframe></article>"
    );
    let doc = extract(
        &html,
        "https://example.org",
        ExtractOptions {
            ready_for_epub: true,
            ..Default::default()
        },
    )
    .content
    .unwrap();
    assert!(
        doc.select_first("iframe, picture, [srcset], [sizes]")
            .is_err()
    );
    let image = doc.select_first("img").unwrap();
    assert_eq!(
        image.as_node().attr_value("src").as_deref(),
        Some("https://example.org/small.png")
    );
    assert_eq!(image.as_node().attr_value("alt").as_deref(), Some("Sketch"));
}

#[test]
fn keep_short_heading_when_no_title_tag_exists() {
    let product = read(&format!(
        "<article><h1>Getting Started</h1><p>{PROSE}</p></article>"
    ));
    assert_eq!(product.title, "Getting Started");
}

#[test]
fn honor_important_and_case_in_inline_visibility() {
    let doc = in_article(
        "<p style='DISPLAY: None !important;display:block'>secret</p><p style='visibility:Hidden !important'>secret</p><p style='display:none; display:block'>shown</p>",
    );
    assert!(!doc.text_contents().contains("secret"));
    assert!(doc.text_contents().contains("shown"));
}

#[test]
fn preserve_explicit_breaks_in_preformatted_code() {
    let doc = in_article("<pre><code>one<br><br>two</code></pre>");
    assert_eq!(
        doc.select_first("code").unwrap().as_node().inner_html(),
        "one<br><br>two"
    );
}

#[test]
fn remove_spacer_breaks_without_losing_anchors_or_inline_breaks() {
    let doc = in_article("<p id='spacer'> <br> </p><p>One<br>Two</p>");
    assert!(doc.select_first("#spacer").is_ok());
    assert_eq!(doc.select("br").unwrap().count(), 1);
    assert!(doc.inner_html().contains("One<br>Two"));
}

#[test]
fn preserve_break_target_before_a_paragraph_with_its_own_id() {
    let doc = read(&format!(
        "<article><br id='jump'>  <p id='first'>{}</p><p><a href='#jump'>Jump back</a></p></article>",
        PROSE.repeat(5)
    )).content.unwrap();
    assert_eq!(doc.select("#jump").unwrap().count(), 1);
    assert!(doc.select_first("#jump + p#first").is_ok());
    assert!(doc.select_first("a[href='#jump']").is_ok());
    assert!(doc.select_first("br").is_err());
}

#[test]
fn preserve_break_targets_when_collapsing_or_trimming_spacing() {
    let doc = in_article(
        "<div><br id='leading'><p>Start</p></div><p><br id='spacer'></p>\
         <br id='a'><br id='b'>Next<p>End</p>",
    );
    let ids: Vec<_> = doc
        .select("#leading, #spacer, #a, #b")
        .unwrap()
        .map(|n| n.as_node().attr_value("id").unwrap())
        .collect();
    assert_eq!(ids, ["leading", "spacer", "a", "b"]);
    assert!(doc.select_first("br").is_err());
}

#[test]
fn recover_lazy_figures_next_to_the_prose() {
    let doc = read(&format!(
        "<article><div class='content'><p>{0}</p><p>{0}</p></div><figure><img data-src='/diagram'><figcaption>Diagram</figcaption></figure></article>",
        PROSE.repeat(3)
    )).content.unwrap();
    assert!(
        doc.select_first("figure img[src='https://example.org/diagram'] + figcaption")
            .is_ok()
    );
}

#[test]
fn section_boundaries_exclude_unrelated_blocks() {
    let html = format!(
        "<article><pre>unrelated</pre><nav><a href='/'>Index</a></nav>\
         <aside role='note'>Useful note</aside><div class='content'><p>{0}</p><p>{0}</p></div>\
         <table><tr><th>Result</th></tr><tr><td>Success</td></tr></table>\
         <article>other article</article><pre>another example</pre></article>",
        PROSE.repeat(3)
    );
    let doc = read(&html).content.unwrap();
    assert_eq!(
        doc.select_first("aside").unwrap().text_contents(),
        "Useful note"
    );
    assert!(doc.select_first("table th").is_ok());
    assert!(doc.select_first("nav, pre").is_err());
    assert!(!doc.text_contents().contains("other article"));
}

#[test]
fn preserve_only_linked_footnotes_inside_the_selected_section() {
    let html = format!(
        "<article><div class='content'><p>{0}<a href='#one'>1</a><a href='#outside'>2</a></p><p>{0}</p></div>\
         <aside role='doc-footnote' id='one'>Explanation</aside>\
         <aside role='doc-footnote' id='two'>Unreferenced</aside></article>\
         <aside role='doc-footnote' id='outside'>Unrelated</aside>",
        PROSE.repeat(3)
    );
    let doc = read(&html).content.unwrap();
    assert!(doc.select_first("a[href='#one']").is_ok());
    assert_eq!(
        doc.select_first("aside#one").unwrap().text_contents(),
        "Explanation"
    );
    assert!(doc.select_first("#two, #outside").is_err());
}

#[test]
fn trailing_discarded_nodes_do_not_consume_the_scoring_limit() {
    let html = format!(
        "<article><p>{}</p><p class='comments'>Ignored</p></article>",
        PROSE.repeat(5)
    );
    let page = extract(
        &html,
        "https://example.org/",
        ExtractOptions {
            max_elements_to_parse: 1,
            ..Default::default()
        },
    );
    assert!(!page.content.unwrap().text_contents().contains("Ignored"));
}

#[test]
fn only_recognized_embed_sources_survive() {
    let doc = in_article(
        "<iframe src='https://unknown.example/' title='https://youtube.com'></iframe><iframe src='https://youtube.com.example/'></iframe><iframe src='//player.vimeo.com/video/1'></iframe>",
    );
    assert_eq!(doc.select("iframe").unwrap().count(), 1);
    assert_eq!(
        doc.select_first("iframe")
            .unwrap()
            .as_node()
            .attr_value("src")
            .as_deref(),
        Some("//player.vimeo.com/video/1")
    );
}

#[test]
fn the_returned_scores_belong_to_the_selected_short_article() {
    let html = format!(
        "<article dir='rtl'><p>{PROSE}</p><table><tr><th>Column</th></tr><tr><td>Cell</td></tr></table></article>"
    );
    let page = read(&html);
    let doc = page.content.unwrap();
    let selected = doc.select_first("article").unwrap();
    assert_eq!(page.dir, "rtl");
    assert!(
        page.score_store
            .readability_score(selected.as_node())
            .is_some()
    );
    assert!(
        page.score_store
            .is_data_table(doc.select_first("table").unwrap().as_node())
    );
    let other = read(&html).content.unwrap();
    assert!(
        page.score_store
            .readability_score(other.select_first("article").unwrap().as_node())
            .is_none()
    );
}

#[test]
fn preserve_image_microdata_without_retaining_document_directives() {
    let doc = in_article(
        "<figure itemscope><img src='diagram.svg'><meta itemprop='width' content='315'><meta itemprop='height' content='240'><meta http-equiv='refresh' itemprop='url' content='0'><figcaption>Dimensions</figcaption></figure>",
    );
    assert!(
        doc.select_first("figure meta[itemprop=width][content='315']")
            .is_ok()
    );
    assert!(
        doc.select_first("figure meta[itemprop=height][content='240']")
            .is_ok()
    );
    assert!(doc.select_first("[http-equiv]").is_err());
}

#[test]
fn promote_only_an_unambiguous_subtitle() {
    let page = |heading: &str| {
        read(&format!(
            "<meta property='og:title' content='Rust Basics'><meta property='og:site_name' content='Press'>\
        <nav><h1>Home</h1></nav><article>{heading}<p>{}</p></article>",
            PROSE.repeat(5)
        ))
    };
    let full = page("<h1>Rust Basics: <em>所有権の仕組み</em></h1><h2>Examples</h2>");
    assert_eq!(full.title, "Rust Basics: 所有権の仕組み");
    let doc = full.content.unwrap();
    assert!(!doc.text_contents().contains("所有権"));
    assert!(doc.select_first("h2").is_ok());
    for heading in [
        "<h1>Rust Basics: Press</h1>",
        "<h1>Rust Basics II</h1>",
        "<div hidden><h1>Rust Basics: Hidden</h1></div>",
        "<h1>Rust Basics:<span hidden>Hidden</span></h1>",
        "<h1>Rust Basics: First</h1><h1>Rust Basics: Second</h1>",
    ] {
        assert_eq!(page(heading).title, "Rust Basics", "{heading}");
    }
}

#[test]
fn compact_prose_outscores_short_navigation() {
    let doc = read(
        "<nav><a href='/'>Other pages</a></nav>\
        <article><p>最初の段落には意味があります。</p><p>これは次の段落の文章です。</p></article>\
        <div>Unrelated footer</div>",
    )
    .content
    .unwrap();
    assert!(doc.text_contents().contains("次の段落"));
    assert!(!doc.text_contents().contains("Unrelated"));
    assert!(doc.select_first("nav").is_err());
}

#[test]
fn promoted_title_keeps_its_link_destination() {
    let product = read(&format!(
        "<title>Rust Basics</title><article><h1 id='top'>Rust Basics: Ownership</h1><p>{}<a href='#top'>Back</a></p></article>",
        PROSE.repeat(5)
    ));
    assert_eq!(product.title, "Rust Basics: Ownership");
    assert_eq!(
        product.content.unwrap().select("[id=top]").unwrap().count(),
        1
    );
}

#[test]
fn join_chapters_across_interruptions_and_follow_endnotes() {
    let doc = read(&format!(
        "<main dir='rtl'><section id='first'><h2>Setup</h2><p>{PROSE}<a id='ref' href='#fn'>1</a></p></section>\
         <div class='newsletter'><p>Subscribe</p></div><div class='ad'>Sponsored</div>\
         <section id='second'><h2>Build</h2><div class='content'><p>{0}</p><p>{0}</p></div></section>\
         <section id='third'><h2>Run</h2><pre><code>cargo run</code></pre></section>\
         <section role='doc-endnotes'><ol><li id='fn'>Footnote <a href='#ref'>return</a></li></ol></section>\
         <aside role='doc-footnote' id='unused'>Unused</aside>\
         <article>Independent story</article><section><h2>Other</h2><p>{PROSE}</p></section></main>",
        PROSE.repeat(5))).content.unwrap();
    let names: Vec<_> = doc
        .select("h2")
        .unwrap()
        .map(|h| h.text_contents())
        .collect();
    assert_eq!(names, ["Setup", "Build", "Run"]);
    assert!(doc.select_first("#fn a[href='#ref']").is_ok());
    assert!(doc.select_first("#ref[href='#fn']").is_ok());
    assert!(doc.select_first("pre code").is_ok());
    for noise in ["Subscribe", "Sponsored", "Unused", "Independent story"] {
        assert!(!doc.text_contents().contains(noise), "{noise}");
    }
}

#[test]
fn chapter_join_stops_at_navigation_and_link_lists() {
    for boundary in [
        "<nav>Menu</nav>",
        "<section><h2>Next</h2><p><a href='/'>More stories on entirely different topics</a></p></section>",
    ] {
        let doc = read(&format!(
            "<article><section><h2>Start</h2><p>{0}</p></section>\
            <section><h2>Continue</h2><p>{0}</p></section>{boundary}\
            <section><h2>Unrelated</h2><p>{PROSE}</p></section></article>",
            PROSE.repeat(4)
        ))
        .content
        .unwrap();
        assert_eq!(doc.select("h2").unwrap().count(), 2);
        assert!(!doc.text_contents().contains("Unrelated"));
    }
}

#[test]
fn responsive_selection_is_explicit_and_preserves_links_and_alt_text() {
    use readable_rs::{ImageSelection::*, select_image_sources};
    for (mode, name) in [
        (Static, "fallback"),
        (HighestQuality, "large"),
        (FitWidth(850), "mid"),
        (FitWidth(250), "small"),
    ] {
        let doc = in_article(
            "<a href='full'><picture id='photo'><img alt='Sketch' src='fallback' srcset='mid 800w,large 1200w, invalid 0w, small 400w'></picture></a>",
        );
        let html = doc.to_string();
        select_image_sources(&doc, Browser);
        assert_eq!(doc.to_string(), html);
        select_image_sources(&doc, mode);
        assert!(doc.select_first("picture,[srcset]").is_err());
        assert!(doc.select_first("#photo").is_ok());
        assert_eq!(
            doc.select_first("a[href] img[alt=Sketch]")
                .unwrap()
                .as_node()
                .attr_value("src")
                .unwrap(),
            format!("https://example.org/book/{name}")
        );
    }
    let doc = in_article(
        "<picture><source media='print' srcset='print 2x'><source srcset='one 1x,two 2x'><img src='fallback'></picture>",
    );
    select_image_sources(&doc, HighestQuality);
    assert!(
        doc.select_first("img[src='https://example.org/book/two']")
            .is_ok()
    );
}

#[test]
fn noscript_recovery_keeps_an_existing_link() {
    let doc = in_article(
        "<a href='large'><img id='diagram' src='preview.png'></a><noscript><img src='full.png'></noscript>",
    );
    assert!(doc.select_first("a[href='https://example.org/book/large'] img#diagram[src='https://example.org/book/full.png']").is_ok());
}

#[test]
fn retain_semantic_content_and_remove_code_controls() {
    let doc = in_article(
        "<details><summary>Definitions</summary><dl><dt>Term</dt><dd>Meaning</dd></dl></details>\
        <blockquote cite='../source'>Quote <cite>Author</cite></blockquote>\
        <table summary='Status'><tr><td>Ready</td></tr></table>\
        <div role='toolbar'><a href='copy'>Copy code</a></div><pre><code>hello</code></pre>",
    );
    for selector in [
        "details summary",
        "dl dt + dd",
        "blockquote[cite='https://example.org/source'] cite",
        "table[summary] td",
        "pre code",
    ] {
        assert!(doc.select_first(selector).is_ok(), "{selector}");
    }
    assert!(!doc.text_contents().contains("Copy code"));
}

#[test]
fn static_selection_skips_empty_sources_and_malformed_descriptors() {
    let doc = in_article(
        "<img src='' srcset='bad 0w, ignore NaNx, good 2x'><img srcset='data:image/png;base64,AAAA 1x, second 2x'>",
    );
    readable_rs::select_image_sources(&doc, readable_rs::ImageSelection::Static);
    assert!(
        doc.select_first("img[src='https://example.org/book/good']")
            .is_ok()
    );
    assert!(
        doc.select_first("img[src='data:image/png;base64,AAAA']")
            .is_ok()
    );
}
