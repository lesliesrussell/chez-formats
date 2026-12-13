<!-- chez-formats-sed.6 -->
# chez-formats

<!-- chez-formats-bhx.2 -->
[![CI](https://github.com/lesliesrussell/chez-formats/actions/workflows/ci.yml/badge.svg)](https://github.com/lesliesrussell/chez-formats/actions/workflows/ci.yml)

TOML, dotenv, CSV and YAML for [Chez Scheme](https://cisco.github.io/ChezScheme/):
parsers and serializers in plain Scheme, with no FFI and no dependencies.
They work under plain `scheme` and under [chun](https://github.com/lesliesrussell/chun).

| Library | Format |
|---|---|
| `(formats toml)` | TOML 1.0. Passes all 679 toml-test cases for 1.0.0. |
| `(formats dotenv)` | `.env` files, with expansion and `dotenv-load!` |
| `(formats csv)` | RFC 4180 plus common practice. Streams rows. |
| `(formats yaml)` | A documented subset of YAML 1.2, safe by default |
| `(formats common)` | Shared error conditions, `null` and date/time records |

Status: 0.1.0. Not yet on the Akku index.

## Install

**chun.** Until the package is on the Akku index, put the libraries on your
library path:

```sh
git clone https://github.com/lesliesrussell/chez-formats vendor/chez-formats
```

```toml
# chun.toml
[package]
libs = ["src", "vendor/chez-formats/src"]
```

Once the package is published, `chun add chez-formats` will do this for you.

**Plain Chez Scheme.** Add the `src` directory to the library path:

```sh
scheme --libdirs /path/to/chez-formats/src --program app.ss
```

**Akku.** `Akku.manifest` is ready. After publishing it will be
`akku install chez-formats`.

## Common API

Every format has the same five entry points. Options trail the input as
key/value pairs:

```scheme
(F-parse-string string option ...)
(F-parse-port   port   option ...)
(F-parse-file   path   option ...)
(F-serialize-string value option ...)
(F-serialize-port   value port option ...)
```

(TOML takes no options.) `*-parse-file` reads UTF-8 and rejects invalid
UTF-8.

### Data model

The same for every format:

| Data | Scheme value |
|---|---|
| table, mapping, record | alist `(("key" . value) ...)` in document order. Keys are always strings. |
| array, sequence, row | vector |
| string | string |
| integer | exact integer |
| float | flonum, including `+inf.0`, `-inf.0`, `+nan.0` |
| boolean | `#t` / `#f` |
| null | the symbol `null` (`null`, `null-value?`) |
| date and time | records from `(formats common)` (TOML only) |

`'()` is the empty table and `#()` the empty array. Parsed documents compare
with `equal?`.

Date and time records: `(make-local-date y m d)`,
`(make-local-time h m s nanosecond)`, `(make-local-datetime date time)`,
`(make-offset-datetime date time offset-minutes)`, with the usual accessors.
`datetime->string` gives RFC 3339 text. The constructors check their fields
(a real calendar date, a time up to 23:59:60.999999999, an offset within
±23:59) and raise an assertion otherwise. <!-- chez-formats-bhx.3 -->

### Errors

Malformed input raises a `&parse-error`. Nothing returns `#f` for failure:

```scheme
(import (chezscheme) (formats common) (formats toml))

(guard (e [(parse-error? e)
           (display (format-error-report e))   ; toml:2:5: expected a value, found #\newline
           (newline)
           (list (parse-error-line e) (parse-error-column e) (condition-message e)))])
  (toml-parse-string "a = 1\nb = \n"))
;; => (2 5 "expected a value, found #\\newline")
```

- `&parse-error` (line and column, 1-based) and `&serialize-error` (a value
  the format can't hold) are both `&format-error`, which is an `&error`.
  `format-error-format` gives `'toml`, `'csv` and so on.
- An uncaught error prints as
  `Exception in toml:2:5: expected a value, found #\newline`.
- Misusing the API, such as an unknown option, raises an assertion
  violation instead.

## TOML

```scheme
(import (chezscheme) (formats toml))

(define config (toml-parse-file "chun.toml"))
(cdr (assoc "name" (cdr (assoc "package" config))))   ; => "chez-formats"

(display
  (toml-serialize-string
    '(("title" . "example")
      ("server" ("host" . "localhost") ("ports" . #(8080 8081))))))
;; title = "example"
;;
;; [server]
;; host = "localhost"
;; ports = [8080, 8081]
```

Supported: all of TOML 1.0. That covers tables, inline tables, arrays of
tables, dotted keys, all four string forms, integers in every base, floats
including `inf` and `nan`, booleans, and offset and local date-times, dates
and times.

- The serializer keeps key order. Tables and arrays of tables after a
  table's last plain value become `[headers]`, and earlier ones are written
  inline. Because of that, `(toml-parse-string (toml-serialize-string x))`
  is `equal?` to `x`.
- Integers are 64-bit. Bigger values are errors in both directions.
- Fractional seconds are kept to the nanosecond.
- TOML has no null, so serializing `null` is an error.

## dotenv

```scheme
(import (chezscheme) (formats dotenv))

(dotenv-parse-string "# settings\nexport HOST=localhost\nURL=\"http://${HOST}:8080\"\n")
;; => (("HOST" . "localhost") ("URL" . "http://localhost:8080"))

(dotenv-load! ".env")                 ; existing variables win
(dotenv-load! ".env" 'override #t)    ; the file wins
```

The dialect, exactly:

- Blank lines and lines starting with `#` are ignored.
- Each entry is `KEY=value`, optionally preceded by `export`, with optional
  spaces around `=`. A key matches `[A-Za-z_][A-Za-z0-9_.-]*`.
- **Unquoted** values run to the end of the line and are trimmed. A `#` at
  the start of the value or after whitespace starts a comment (`a#b` is a
  value). Backslashes are literal.
- **`'single quotes'`** are literal: no escapes and no expansion, on one
  line.
- **`"double quotes"`** may span lines. The escapes are `\n \r \t \" \\ \$`,
  and any other backslash is kept as written.
- After a closing quote, only spaces and a comment may follow.
- **Expansion** works in unquoted and double-quoted values: `$NAME`,
  `${NAME}`, `${NAME:-default}` (when unset or empty) and `${NAME-default}`
  (when unset). A name refers to an earlier line of the file, then the
  environment, then `""`. With `dotenv-load!` and no `'override`, existing
  environment variables take precedence, since those are the values that
  survive loading.
- If a key appears twice, the last value wins, and the key keeps its first
  position.
- CRLF line endings and a UTF-8 BOM are accepted.

Options for `dotenv-parse-*`: `'expand` (default `#t`) and `'environment`
(a procedure from a name to a string or `#f`; default `getenv`). The
serializer quotes any value that isn't a plain word and escapes `$`, so
reading the output back never expands anything.

## CSV

```scheme
(import (chezscheme) (formats csv))

(csv-parse-string "name,born\nAda,1815\n\"Hopper, Grace\",1906\n" 'header #t)
;; => #((("name" . "Ada") ("born" . "1815"))
;;      (("name" . "Hopper, Grace") ("born" . "1906")))

;; Streaming: one row in memory at a time
(call-with-input-file "big.csv"
  (lambda (port)
    (csv-for-each (lambda (record) (display (cdr (assoc "id" record))) (newline))
                  port 'header #t)))

;; Writing
(let ([w (make-csv-writer (current-output-port) 'delimiter #\tab 'newline "\n")])
  (csv-write w '#("a" "b c"))
  (csv-write w '#("1" "2")))
```

- **Reading options:** `'delimiter` (default `#\,`; `#\tab` and `#\;` are
  common), `'header` (`#t` gives records keyed by the header row) and
  `'skip-blank-lines`.
- **Streaming:** `make-csv-reader`, `csv-read` (returns a row, a record or
  eof), `csv-reader-header` and `csv-for-each`. On the writing side,
  `make-csv-writer` and `csv-write`.
- **Rules:** quoted fields may hold delimiters, line breaks and `""`. LF,
  CRLF and CR all end a record, and a BOM is skipped. A `"` inside an
  unquoted field is kept as an ordinary character. A blank line is a row
  with one empty field.
- **Header mode is strict:** every record needs exactly the header's field
  count, and column names must be unique.
- **Writer options:** `'delimiter`, `'newline` (`"\r\n"` by default, as
  RFC 4180 says, or `"\n"`), and `'header`. Pass `#t` to take the header
  from the first record's keys, or a vector of column names. The writer
  quotes only fields that need it.

## YAML

```scheme
(import (chezscheme) (formats yaml))

(yaml-parse-string "
defaults: &defaults
  adapter: postgres
  host: localhost
development:
  <<: *defaults
  database: dev
ports: [80, 443]
")
;; => (("defaults" ("adapter" . "postgres") ("host" . "localhost"))
;;     ("development" ("adapter" . "postgres") ("host" . "localhost") ("database" . "dev"))
;;     ("ports" . #(80 443)))

(display (yaml-serialize-string '(("name" . "app") ("tags" . #("a" "b")))))
;; name: app
;; tags:
;;   - a
;;   - b
```

**Supported subset:**

- Block mappings and sequences, including compact forms (`- key: value`,
  and a sequence at the same indentation as its key).
- Flow collections (`[a, b]`, `{a: 1}`, `[a: 1]`).
- Scalars: plain (multi-line too), single-quoted, and double-quoted with
  every escape.
- Block scalars `|` and `>`, with chomping (`-`, `+`) and indentation
  indicators.
- Comments.
- Anchors and aliases.
- **Merge keys `<<`**, an extension from YAML 1.1 that docker-compose and
  CI files rely on. The mapping's own keys win over merged ones, and earlier
  merges win over later ones.
- The core-schema tags `!!str !!int !!float !!bool !!null !!map !!seq`.
- `%YAML` directives and multi-document streams (`---`, `...`).

**Scalars follow the YAML 1.2 core schema only:**
- `null`, `~` and an empty value are `null`.
- `true`/`false` in three capitalizations are booleans.
- Decimal integers and `0o17` / `0xff` are integers, and `.inf` / `.nan`
  are floats.
- Everything else is a string: `yes`, `no`, `on` and `off` stay strings, and
  `0777` is 777.
- Keys are always strings, taken from their source text: `1: a` gives
  `("1" . "a")`.

**Rejected:** these raise an error saying
`unsupported YAML feature: ...` and naming the feature, instead of being
misread:
- explicit keys (`? key`);
- sequences, mappings or aliases as keys, and empty keys;
- any other tag (`!foo`, `!!binary`, `!!set`, `!!omap`, `!!timestamp`);
- `%TAG` directives.

Duplicate keys are an error.

**Safety:** tags never run code. These options set the limits:
- `'max-size`: input characters, default 16 Mi.
- `'max-depth`: collection nesting, counted through aliases; default 512.
- `'max-nodes`: nodes with every alias expanded; default 1,000,000. A
  billion-laughs input fails at the alias that crosses the limit, and the
  check costs linear time.
- Number text is at most 4096 characters (in TOML too), because converting
  longer digit strings is slow. Longer number text is a parse error; quote
  it to get a string. <!-- chez-formats-bhx.3 -->

**Documents:** a stream with two or more documents is an error unless you
pass `'all-documents #t`, which returns a vector of documents. An empty
stream gives `null`.

**Serializer:** block style with two-space indentation. A string is
written plain when it reads back unchanged, and double-quoted otherwise.
Dates are written as strings. Anchors are never written.

Conformance: every case in the YAML test suite (402 cases) either gives
exactly the expected data or raises an error. 250 valid cases parse, 58 are
rejected as unsupported, and all 94 invalid ones are rejected. See
DECISIONS.md D12.

## Performance

Measured with `just bench` on an Apple M3, with Chez 10.4.1:

| Input | Time | Limit in the test |
|---|---|---|
| CSV, 11.8 MB, 120,000 records with quoted multi-line fields, streamed from a file | 116 ms | 30 s |
| TOML, 1.3 MB, 4,000 array-of-tables entries, from a file | 43 ms | 30 s |
| YAML, 1.7 MB of block YAML, 20,000 entries (not part of `bench`) | about 52 ms | |

The limits are deliberately loose. They catch accidental quadratic behavior,
not small slowdowns.

## Tests

```sh
just test        # under chun:       chun test
just test-chez   # under plain Chez: chez --libdirs src:tests/lib:tests/shim --script tests/run.ss tests/*.test.ss
just bench       # print the performance numbers
just check       # both test runs (what CI runs)
```

On Linux the upstream binary is `scheme`, so use `CHEZ=scheme just test-chez`.

- Test files are `tests/*.test.ss` and use `(chun test)`. For plain Chez,
  `tests/shim` provides the same API.
- The suites include the official toml-test (TOML 1.0.0) and the YAML test
  suite, both vendored. There are also RFC 4180 edge cases, round trips for
  every serializer, malformed-input tests that check error positions, and
  fuzz tests. The fuzz tests feed random and truncated input and require a
  parse or a format error. `FUZZ_SEED` and `FUZZ_ITERATIONS` change the
  defaults.

## Known limitations

- The libraries import `(chezscheme)` (for record equality and
  `putenv`), so they run on Chez Scheme only.
- YAML: see the rejected features above. There is no YAML 1.1 mode (no
  `yes`/`no` booleans), no comment preservation, and serializing doesn't
  keep the input's style.
- TOML: comments and formatting aren't kept on a round trip.
- CSV: the quote character is always `"`.
- dotenv: there's no command substitution (`$(...)`), by design.

Design decisions and their reasons are in [DECISIONS.md](DECISIONS.md). The
survey of existing libraries is in [NOTES.md](NOTES.md).

## License

Apache-2.0. See `LICENSE` and `NOTICE`.
