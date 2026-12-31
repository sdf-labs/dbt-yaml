//! Deterministic synthetic YAML corpus shaped after dbt workloads.
//!
//! All documents stay inside the YAML 1.1/1.2 common subset (no `yes`/`on`
//! booleans, no sexagesimal or octal scalars) so that libyaml (1.1-ish) and
//! saphyr (1.2) parse them identically.
//!
//! A saved baseline is comparable only if these documents do not change.

use indoc::{formatdoc, indoc};
use std::fmt::Write as _;

/// Indents each line of `text` after the first by `width` spaces, and drops
/// the trailing line break. Put the result at column `width` of a template,
/// so that every line of `text` starts at that column.
fn nest(text: &str, width: usize) -> String {
    let line_break = format!("\n{}", " ".repeat(width));
    text.trim_end_matches('\n').replace('\n', &line_break)
}

/// One realistic dbt model entry, parameterized by index for uniqueness.
fn model_entry(i: usize) -> String {
    let columns: String = (0..4).map(column_entry).collect();
    formatdoc! {"
        - name: stg_model_{i}
          description: Cleaned and conformed staging model number one
          config:
            materialized: view
            tags: ['nightly', 'core']
          columns:
            {columns}
          meta:
            owner: data-team
            sla_hours: 24
        ",
        columns = nest(&columns, 4),
    }
}

/// One column of a model entry. The first column has inline tests.
fn column_entry(c: usize) -> String {
    let tests = if c == 0 {
        "tests: [unique, not_null]"
    } else {
        indoc! {"
            tests:
              - not_null
              - accepted_values:
                  values: ['a', 'b', 'c']
        "}
    };
    formatdoc! {"
        - name: col_{c}
          description: A column with a description that is reasonably long
          data_type: varchar
          {tests}
        ",
        tests = nest(tests, 2),
    }
}

/// dbt `schema.yml`-style document with `models` entries.
pub fn dbt_schema(n_models: usize) -> String {
    let models: String = (0..n_models).map(model_entry).collect();
    formatdoc! {"
        version: 2

        models:
          {models}
        ",
        models = nest(&models, 2),
    }
}

/// Scanner-bound input: long flow sequences of short plain scalars.
pub fn scalars(n: usize) -> String {
    let rows: String = (0..n)
        .step_by(50)
        .map(|row| {
            let items: Vec<String> = (row..row + 50).map(|i| format!("item_{i}")).collect();
            format!("- [{}]\n", items.join(", "))
        })
        .collect();
    formatdoc! {"
        values:
          {rows}
        ",
        rows = nest(&rows, 2),
    }
}

/// Literal and folded block scalars with ~8 lines of text each.
pub fn block_scalars(n: usize) -> String {
    let body: String = (0..8)
        .map(|l| format!("line {l} of some longer prose text that a description might contain\n"))
        .collect();
    (0..n)
        .map(|i| {
            formatdoc! {"
                doc_{i}:
                  body: |
                    {body}
                  summary: >
                    folded summary text for entry
                ",
                body = nest(&body, 4),
            }
        })
        .collect()
}

/// Heavy use of anchors, aliases, and merge keys (all YAML 1.1/1.2 common).
pub fn anchors(n: usize) -> String {
    let defs: String = (0..n)
        .map(|i| {
            formatdoc! {"
                base_{i}: &a{i}
                  materialized: table
                  tags: ['x', 'y']
                  owner: team_{team}
                ",
                team = i % 7,
            }
        })
        .collect();
    let uses: String = (0..n)
        .map(|i| {
            formatdoc! {"
                m_{i}:
                  <<: *a{i}
                  extra: *a{i}
            "}
        })
        .collect();
    formatdoc! {"
        defs:
          {defs}
        uses:
          {uses}
        ",
        defs = nest(&defs, 2),
        uses = nest(&uses, 2),
    }
}

/// Mixed block/flow nesting, about 8 levels deep per unit.
pub fn nested(n: usize) -> String {
    let mut s = String::new();
    for i in 0..n {
        writeln!(s, "root_{i}:").unwrap();
        for depth in 1..=8 {
            let indent = "  ".repeat(depth);
            writeln!(s, "{indent}level_{depth}:").unwrap();
            writeln!(s, r#"{indent}  key: {{a: 1, b: [x, y], c: "str"}}"#).unwrap();
        }
    }
    s
}

/// A multi-document stream of many small documents.
pub fn multidoc(n: usize) -> String {
    let documents: String = (0..n)
        .map(|i| {
            formatdoc! {"
                ---
                name: doc_{i}
                value: {i}
                flags: [true, false]
            "}
        })
        .collect();
    documents + "...\n"
}

/// Non-ASCII content: CJK, accented Latin, emoji, mixed with ASCII.
pub fn unicode(n: usize) -> String {
    let entries: String = (0..n)
        .map(|i| {
            formatdoc! {r#"
                - name: "modèle_{i}日本語"
                  note: "説明テキスト avec des accents éàü 🚀 {i}"
            "#}
        })
        .collect();
    formatdoc! {"
        entries:
          {entries}
        ",
        entries = nest(&entries, 2),
    }
}

/// Quoted scalars with escapes (exercises escape handling in the scanner).
pub fn quoted(n: usize) -> String {
    let strings: String = (0..n)
        .map(|i| {
            formatdoc! {r#"
                - 'single quoted ''escape'' {i}'
                - "double \"quoted\" \u00e9 value {i}"
            "#}
        })
        .collect();
    formatdoc! {"
        strings:
          {strings}
        ",
        strings = nest(&strings, 2),
    }
}

pub struct Case {
    pub name: &'static str,
    pub doc: String,
}

/// The full corpus. Sizes: tiny ~2KB, small ~25KB, medium ~800KB,
/// large ~11MB; shape files land in the 250KB-2MB range.
pub fn corpus() -> Vec<Case> {
    let cases: Vec<(&str, String)> = vec![
        ("tiny_schema", dbt_schema(2)),
        ("small_schema", dbt_schema(25)),
        ("medium_schema", dbt_schema(800)),
        ("large_schema", dbt_schema(11000)),
        ("scalars", scalars(25_000)),
        ("block_scalars", block_scalars(3_000)),
        ("anchors", anchors(4_000)),
        ("nested", nested(1_500)),
        ("multidoc", multidoc(6_000)),
        ("unicode", unicode(6_000)),
        ("quoted", quoted(6_000)),
    ];
    cases
        .into_iter()
        .map(|(name, doc)| Case { name, doc })
        .collect()
}
