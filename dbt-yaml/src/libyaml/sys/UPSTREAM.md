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
  - `dead_code` and `unused_imports` are allowed until the unused code is
    removed.

### Fixes from libyaml

None.

### Local fixes that are not in libyaml

None.

## libyaml commits after 0.2.5

Reviewed up to libyaml 0.2.7 (`1ebd83d894`).

| libyaml commits | Change | Status |
|---|---|---|
| `51843fe4`, `8362c8dd`, `ab16c938`, `2ca0fab2`, `849d0aef`, `90a56d45`, `81675b34` | Limit the nesting depth of collections to 1000 (CVE-2026-44842) | Not ported |
| `588eabff`, `840b65c4` | Parse `]` directly after `?` in a flow sequence, for example `[?]` | Not ported |

The other commits change only the build, the CI, the tests, or the
documentation.

To find new changes, compare the last reviewed commit with `master`:

```sh
gh api repos/yaml/libyaml/compare/1ebd83d894...master \
  --jq '.files[] | select(.filename | startswith("src/")) | .filename'
```

Port each change in `src/*.c` to the file with the same name in this
directory. Then add a row to the table above.
