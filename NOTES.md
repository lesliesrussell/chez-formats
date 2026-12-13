<!-- chez-formats-sed.1 -->
# Prior art (surveyed 2026-12-13)

What already exists for TOML, .env, CSV and YAML in Chez Scheme, so this
library duplicates nothing silently.

## Akku index

Source: `https://archive.akkuscm.org/archive/Akku-index.scm`, 438 packages.

| Format | Package | Latest | License | State | Notes |
|---|---|---|---|---|---|
| CSV | `chez-csv` | 2.0.2-alpha | GPL-3.0-or-later | alpha | Reads the whole input into a vector of vectors (no streaming). Dialects (delimiter, quote char, line ending). No header records, no BOM handling. Depends on `chez-srfi`. GPL can't be folded into an Apache-2.0 package. |
| CSV | `chez-stats` | 0.1.6 | MIT | maintained (last push 2026-04) | `read-delim` / `write-delim` are a small part of a statistics library. Reads whole files into lists; no streaming or header records. Depending on it would pull in a statistics library. |
| TOML | none | | | | |
| YAML | none | | | | |
| dotenv | none | | | | |

Nearby but out of scope: `jsonparse`, `arew-json`, `json-tools` (JSON is
handled by `(chun json)`), `ufo-xml` (XML), `(chibi config)` (an
s-expression config system, not a file format).

**Name check:** no package is called `chez-formats`. The closest name is
`image-formats`, whose libraries are `(image png)` and
`(image private zlib)`, so the `(formats ...)` namespace is free as far as
the index shows. The index doesn't list library names, so a package could
still use `(formats ...)` internally without it showing up here.

## Thunderchez

`ovenpasta/thunderchez` (last push 2024-09) has `json.sls` and FFI bindings,
but no TOML, CSV, YAML or dotenv library.

## chun

chun reads `chun.toml` with the Rust crate `toml_edit` (`Cargo.toml`), so
there is no Scheme TOML parser to extract. Later, chun could use
`(formats toml)` for Scheme programs that read their own `chun.toml`, but
chun itself has no reason to switch.

`(chun test)` (`runtime/chun-test.sls`) supplies `describe`, `test`,
`assert-equal` (expected first), `assert-true`, `assert-false`,
`assert-raises`, `test-skip`, `test-only` and `test-timeout`. `chun test`
runs every `*.test.ss` file in parallel with a 5 s limit per test.

chun and Akku install **every `.sls` file** in a package. Test-only
libraries here are therefore `.ss` files (Chez loads them, the installers
ignore them).

## Conclusion

Nothing on the index meets the brief (streaming CSV with header records,
TOML 1.0, a YAML subset, dotenv), and the one dedicated CSV package is GPL.
All four formats are written here from scratch.
