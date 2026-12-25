# Changelog

## 0.3.1

### Breaking change

- `NodeScoreStore` no longer implements `Send` or `Sync`. The store now keeps weak references to scored nodes so a newly allocated node cannot inherit a discarded node’s score. Keep the store with its DOM on the extraction thread. To send results to another thread, copy the numeric scores you need or use the owned report from `extract_with_diagnostics`.

### Added

- Join related headed sections within one article, section or main container. The parser can skip ads and signup prompts while retaining code samples, figures, tables and linked endnotes.
- Inspect candidate scores, rejected siblings, retry outcomes and confidence with `extract_with_diagnostics`. Query individual scores and table classifications with `NodeScoreStore::readability_score` and `NodeScoreStore::is_data_table`.
- Choose responsive image sources with `select_image_sources` and `ImageSelection`. Browser markup remains the default. Static readers can select the fallback, largest candidate or a preferred maximum width.

### Changed

- A single visible H1 can supply a subtitle missing from metadata. Short sentences in Chinese, Japanese and Korean can contribute to article scoring.
- Each extraction attempt now has its own DOM, byline, direction and scores. If all passes fall short of `char_threshold`, the longest meaningful result wins. The stricter pass wins ties.
- `max_elements_to_parse` limits scoring per attempt. An over-limit attempt stops retries and preserves any earlier best result. `ready_for_epub` now flattens responsive images and removes embedded frames and objects.
- Reduced repeated DOM traversal and text allocation. Added benchmarks for large articles, nested content and short pages with retries.

### Fixed

- Failed extraction returns metadata with `content: None` when no meaningful result survives. Removed scripts and hidden content no longer reappear through a fallback.
- Preserve fragment targets on discarded line breaks and referenced title headings. Retain table geometry, captions, citation URLs, body microdata, preformatted code and MathML spacing.
- Recover lazy images, including extensionless sources, and keep links around images replaced by `noscript` fallbacks. Resolve responsive image URLs without splitting commas inside data URLs.

## 0.2.5

- Preserve Rust source from browser-rendered Aquascope examples.

## 0.2.4

- Convert Aquascope embeds into static Rust code blocks.
