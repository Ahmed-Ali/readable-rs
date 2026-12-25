// Copyright (c) 2024 Ahmed Ali
// SPDX-License-Identifier: Apache-2.0

//! Run with `cargo bench --bench extraction`. Timings include DOM teardown.
use readable_rs::{ExtractOptions, extract};
use std::hint::black_box;
use std::time::{Duration, Instant};

fn measure(label: &str, html: &str, iterations: u32) {
    let run = || {
        let page = extract(
            black_box(html),
            "https://example.org/",
            ExtractOptions::default(),
        );
        assert!(black_box(page).content.is_some());
    };
    run();
    let mut samples = [Duration::ZERO; 9];
    for sample in &mut samples {
        let start = Instant::now();
        for _ in 0..iterations {
            run();
        }
        *sample = start.elapsed() / iterations;
    }
    samples.sort_unstable();
    println!(
        "{label}: median {:?} per extraction",
        samples[samples.len() / 2]
    );
}

fn main() {
    let paragraph = "<p>Some prose, with a <a href='next'>short reference</a> and an explanation of the details. More text follows.</p>";
    measure(
        "large article",
        &format!("<article>{}</article>", paragraph.repeat(400)),
        4,
    );
    measure(
        "nested article",
        &format!(
            "<article>{}{}{}</article>",
            "<div>".repeat(80),
            paragraph.repeat(15),
            "</div>".repeat(80)
        ),
        8,
    );
    measure(
        "short page with retries",
        &format!("<article>{paragraph}</article>"),
        100,
    );
}
