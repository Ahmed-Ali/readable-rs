# readable-rs

A native Rust implementation of the [Readability](https://github.com/mozilla/readability) algorithm for extracting the main readable content from HTML pages, stripping away navigation, ads, and other clutter.

The crate uses Mozilla’s scoring and retry strategy, with additional handling for technical articles, responsive images, and preformatted code.

## Installation

```toml
[dependencies]
readable-rs = "0.3.1"
```

Upgrading from 0.2.x? See the [changelog](CHANGELOG.md) for the `NodeScoreStore` threading change and extraction behavior updates.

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

A single visible H1 can supply a subtitle when it extends the metadata title after a colon or long dash. Ambiguous headings and known site-name suffixes leave the original title intact. Short Chinese, Japanese and Korean sentences can contribute to scoring when they contain at least ten script characters and end with full-width sentence punctuation.

The parser can join two or more headed sibling sections inside the same `main`, `article` or `section`. It looks for low link density and substantive prose or a supporting code sample, captioned figure or data table. It skips labeled ads and signup prompts, respects navigation and independent article boundaries, and checks endnote links across the selected sections. This heuristic targets structured articles. It does not combine arbitrary cards or fetch additional pages.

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

## Responsive images

The default output keeps responsive markup. To choose a single source after extraction, leave `ready_for_epub` off and call `select_image_sources` on the returned DOM. The helper modifies that DOM in place and never downloads files.

```rust
use readable_rs::{extract, select_image_sources, ExtractOptions, ImageSelection};

let html = "<article><img srcset='small.jpg 400w, large.jpg 1200w'></article>";
let page = extract(html, "https://example.org/", ExtractOptions::default());
if let Some(content) = &page.content {
    select_image_sources(content, ImageSelection::FitWidth(800));
}
```

| Selection | Behavior |
|---|---|
| `Browser` | Leave the DOM unchanged |
| `Static` | Prefer the fallback `src`, then the first valid candidate. EPUB mode uses this policy |
| `HighestQuality` | Choose the largest declared width, or the highest density if only densities are available |
| `FitWidth(px)` | Choose the largest width within the limit, or the smallest if all exceed it. Density-only sets use the highest density |

Selection prefers the image’s own source set. Without one, it can use the first unconditional picture source. It does not evaluate media queries or test format support.

## Inspecting extraction

```rust
use readable_rs::{extract_with_diagnostics, ExtractOptions};

let (_, report) = extract_with_diagnostics(
    "<article><p>A short update.</p></article>",
    "https://example.org/",
    ExtractOptions::default(),
);
for pass in &report.attempts {
    println!("{:?} ({} characters)", pass.outcome, pass.characters);
}
println!("Winning pass {:?}, confidence {:?}", report.selected_attempt, report.confidence());
```

`extract_with_diagnostics` returns the same product as `extract` plus an owned report. It works in release builds independently of the debug flag. Each attempt records its settings, scores, selected container, fallback use and assembly decisions. Candidate and rejection samples are capped at 16 each. Element IDs can contain sensitive information. Confidence summarizes the available evidence and is not a calibrated probability.

The DOM and score store use reference-counted node identities and remain single-threaded. The report contains no DOM references and can cross thread boundaries. Run `cargo bench --bench extraction` to measure large articles, deeply nested content and short pages that require retries.

## Releasing

From a checkout of this repository, update the version in `Cargo.toml`, `Cargo.lock` and the installation example. Add a matching `## X.Y.Z` section to `CHANGELOG.md` and commit the changes on `main`. The script uses a clean copy of the current commit and ignores uncommitted files.

```sh
./scripts/release.sh --dry-run
./scripts/release.sh --publish
```

The Bash script defaults to a dry run. It checks formatting, Clippy, tests, documentation and Cargo packaging. Publishing also requires `curl`, `jq`, GitHub CLI authentication (`gh auth login`), Git push access and crates.io credentials (`cargo login` or `CARGO_REGISTRY_TOKEN`).

`--publish` pushes **all pending commits on main** and the annotated version tag together to `origin`, publishes the crate, then creates the GitHub release using that version’s changelog entry. If publication stops partway through, rerun on the same commit. The script checks existing tags and verifies the archive checksum before skipping an existing upload. A yanked version cannot be reused.

## License

Apache-2.0 — see [LICENSE](LICENSE) and [NOTICE](NOTICE).
