# readable-rs

A native Rust implementation of the [Readability](https://github.com/mozilla/readability) algorithm for extracting the main readable content from HTML pages, stripping away navigation, ads, and other clutter.

The crate uses Mozilla’s scoring and retry strategy, with additional handling for technical articles, responsive images, and preformatted code.

## Installation

```toml
[dependencies]
readable-rs = "0.2.5"
```

## Usage

```rust
use readable_rs::{extract, ExtractOptions};

let html = r#"
    <html><body>
        <article>
            <h1>My Article</h1>
            <p>Short articles can still be extracted. The character threshold
            controls how long the extractor keeps trying.</p>
        </article>
        <nav><a href="/">Home</a><a href="/about">About</a></nav>
    </body></html>
"#;

let product = extract(html, "https://example.com/article", ExtractOptions::default());

if let Some(content) = &product.content {
    println!("Title:   {}", product.title);
    println!("Byline:  {}", product.by_line);
    println!("Content: {}", content);
}
```

## How it works

The extractor reads page metadata, recovers image fallbacks, removes scripts and clutter, and scores candidate containers by text length, punctuation, class names, and link density. Inside an article or section it can keep adjacent supporting material such as code blocks, captioned figures, data tables, and notes together with their headings and explanatory paragraphs. It also follows local links from the winning block to sibling `aside[role="doc-footnote"]` elements within that article or section.

When a pass falls below `char_threshold` (default 500), extraction retries with progressively relaxed options. Each pass has its own DOM and scores. The longest meaningful result wins if no pass reaches the threshold. A cleaned media-only page can succeed. If cleanup leaves nothing, `content` is `None` and the product retains the available metadata.

Sanitize untrusted output before rendering it. Extraction preserves some original attributes and recognized media embeds.

For pages that use Aquascope, such as [Brown's Rust Book](https://rust-book.cs.brown.edu/#content-changes), the extractor reads the Rust source from `data-code` in both the original HTML and the page rendered by a browser. Each example becomes a static `<pre><code>` block that includes lines the interactive view hides and omits the editor controls and diagrams.

## Configuration

All options live on [`ExtractOptions`](https://docs.rs/readable-rs/latest/readable_rs/struct.ExtractOptions.html):

| Field | Default | Description |
|-------|---------|-------------|
| `char_threshold` | 500 | Character count at which retries stop |
| `strip_unlikelys` | true | Remove elements that look like navigation/ads |
| `clean_conditionally` | true | Remove low-density elements (few commas, high link ratio) |
| `weight_classes` | true | Use class/id names to adjust scoring |
| `remove_style_tags` | true | Strip `<style>` elements |
| `keep_classes` | true | Preserve CSS classes on output nodes |
| `ready_for_epub` | false | Flatten responsive images to one source and remove frames, objects and embeds |
| `max_elements_to_parse` | 0 | Maximum number of elements passed to scoring per attempt. Zero means unlimited. An over-limit pass stops retries and returns any earlier best result or metadata alone |
| `n_top_candidates` | 5 | Highest-ranked candidates considered together |
| `classes_to_preserve` | empty | Additional classes retained when `keep_classes` is false |
| `link_density_modifier` | 0 | Adjustment to link density thresholds during cleanup |
| `keep_heading_hierarchy` | false | Demote subheadings together with retained H1s |
| `debug` | false | Print stage timings and candidate and retry details to stderr in debug builds |

The scoring limit applies after HTML parsing and cleanup. EPUB mode leaves asset downloading, packaging, and final validation to the caller. Inspect the winning pass with `product.score_store.readability_score(&node)` and `product.score_store.is_data_table(&node)`.

## License

Apache-2.0 — see [LICENSE](LICENSE) and [NOTICE](NOTICE).
