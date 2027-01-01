# Upstream sources

This directory is a copy of unsafe-libyaml, with changes for dbt-yaml.

## Base versions

| Project | Version | Git commit | License |
|---|---|---|---|
| [unsafe-libyaml](https://github.com/dtolnay/unsafe-libyaml) | 0.2.11 | `a7b8d1fbd93aefbca3003dcb5fcc6a9c2297e968` | MIT, `LICENSE-unsafe-libyaml` |
| [libyaml](https://github.com/yaml/libyaml) | 0.2.5 | `2c891fc7a770e8ba2fec34fc6b545c672beb37e6` | MIT, `LICENSE-libyaml` |

unsafe-libyaml is libyaml 0.2.5, translated from C to Rust with c2rust.
unsafe-libyaml is archived (RUSTSEC-2024-0449), so new fixes come only
from libyaml.

## Changes in this copy

### Changes to make the copy a module of dbt-yaml

- `src/lib.rs` of unsafe-libyaml is `mod.rs`. The programs in `src/bin/`
  and the tests in `tests/` are not copied.
- Paths: `crate::` is `super::`, and `pub use crate::` in `mod.rs` is
  `pub use self::`. The `__assert!` macro uses `$crate::libyaml::sys::`.
- `#![no_std]`, `extern crate alloc`, and `#![doc(html_root_url)]` are
  removed. `alloc::alloc` is `std::alloc`.
- Lints:
  - `#![warn(clippy::pedantic)]` is removed, because dbt-yaml does not use
    the pedantic lints.
  - `unused_assignments` is allowed. Some macros set a local pointer to null
    after they free it, and new compilers warn about this.
  - `clippy::needless_bool` is allowed.
- The yaml_parser_t and yaml_emitter_t structs no longer have the
  `#[cfg(doc)]` copies of the error fields, or the `Deref` impls to the
  `_prefix` structs. unsafe-libyaml needs these only to show the error
  fields to other crates.

### Removed code

dbt-yaml does not use this code. The compiler checks that no other unused
code stays: `dead_code` is not allowed in this module.

- The loader (`loader.rs`, `yaml_parser_load`) and the dumper (`dumper.rs`,
  `yaml_emitter_open`, `yaml_emitter_dump`, `yaml_emitter_close`).
- The document API: `yaml_document_t`, `yaml_node_t`, the `yaml_document_*`
  functions, `yaml_alias_data_t`, `yaml_anchors_t`, and the fields of the
  parser and the emitter that only the loader and the dumper use.
  `YAML_COMPOSER_ERROR` is removed, because only the loader sets it.
- UTF-16:
  - The parser always reads UTF-8. `yaml_parser_initialize` sets the
    encoding to `YAML_UTF8_ENCODING`. `yaml_parser_set_encoding` and
    `yaml_parser_determine_encoding` are removed. dbt-yaml removes a
    UTF-8 byte order mark before the parser gets the input.
  - The emitter always writes UTF-8, so it does not write a byte order
    mark. `raw_buffer` of the emitter is removed. It was a 32 KiB
    allocation for each emitter.
  - `YAML_UTF16LE_ENCODING` and `YAML_UTF16BE_ENCODING` are removed.
- Other unused functions: `yaml_parser_scan`, `yaml_parser_set_input`,
  `yaml_emitter_set_output_string`, `yaml_emitter_set_encoding`,
  `yaml_emitter_set_canonical`, `yaml_emitter_set_indent`,
  `yaml_emitter_set_break`, and `yaml_alias_event_initialize`.
- The parser states `YAML_PARSE_BLOCK_NODE_OR_INDENTLESS_SEQUENCE_STATE`
  and `YAML_PARSE_FLOW_NODE_STATE`. libyaml never goes into these states.
- Code that only the removed code uses, for example `memcmp` and
  `STACK_LIMIT!`.

The enum values with the discriminant 0, for example `YAML_NO_EVENT`, have
`#[expect(dead_code)]`. The code never names them, but memory that
`memset` sets to zero has these values.

### Fixes from libyaml

- Nesting limit (libyaml 0.2.6, CVE-2026-44842): the scanner stops with
  "exceeded maximum nesting depth" when a new collection makes the number
  of unclosed `[` and `{` plus the number of indentation levels too large.
  As in libyaml, a flow collection can be at depth 1000, but a block
  collection can only be at depth 999. This copy is different from libyaml
  in two ways:
  - The limit is the field `max_nest_level` of `yaml_parser_t`, and
    `yaml_parser_initialize` sets it to 1000. libyaml uses a global
    variable, and its `yaml_set_max_nest_level` changes the limit for all
    parsers. This copy has no such function.
  - The function `yaml_parser_check_nest_level` does the check. libyaml
    uses the `STACK_LIMIT` macro.
- Explicit key before the end of a flow sequence (libyaml 0.2.6): in
  `yaml_parser_parse_flow_sequence_entry_mapping_key`, a `]` directly after
  `?` ends the key and the sequence. libyaml 0.2.5 skips the `]`, so it
  rejects `[?]` and accepts `[?] ]`.

### Local fixes that are not in libyaml

- Tags with flow indicators: `yaml_emitter_write_tag_content` now
  percent-encodes `,`, `[`, and `]` in the suffix of a shorthand tag, for
  example `!a%2Cb` for the tag `!a,b`. Since libyaml 0.2.5, the scanner
  accepts these characters only in a verbatim tag and in a `%TAG` prefix,
  so the emitter wrote tags that the scanner rejects. In verbatim tags and
  in `%TAG` prefixes, the emitter still writes these characters without
  change. libyaml `master` still has this problem.

## libyaml commits after 0.2.5

Reviewed up to libyaml 0.2.7 (`1ebd83d894`).

| libyaml commits | Change | Status |
|---|---|---|
| `51843fe4`, `8362c8dd`, `ab16c938`, `2ca0fab2`, `849d0aef`, `90a56d45`, `81675b34` | Limit the nesting depth of collections to 1000 (CVE-2026-44842) | Ported |
| `588eabff`, `840b65c4` | Parse `]` directly after `?` in a flow sequence, for example `[?]` | Ported |

The other commits change only the build, the CI, the tests, or the
documentation.

To find new changes, compare the last reviewed commit with `master`:

```sh
gh api repos/yaml/libyaml/compare/1ebd83d894...master \
  --jq '.files[] | select(.filename | startswith("src/")) | .filename'
```

Port each change in `src/*.c` to the file with the same name in this
directory. Then add a row to the table above.
