<!-- chez-formats-sed.1 -->
# Design decisions

Each entry records a choice, what was rejected, and why. Owner decisions
are marked **[owner]**.

## D1. One data model for every format

| Data | Scheme value |
|---|---|
| table / mapping / record | association list `(("key" . value) ...)` in source order |
| array / sequence / row | vector |
| string | string |
| integer | exact integer |
| float | flonum (`+inf.0`, `-inf.0`, `+nan.0` included) |
| boolean | `#t` / `#f` |
| null | the symbol `null` (exported as `null`, tested with `null-value?`) |
| date and time | records from `(formats common)` |

Why alists over hashtables: they keep source order, which the serializers
need for stable output and round trips. They compare with `equal?`, so tests
and users can compare whole documents. They print readably and work with
`assoc`. Config files are small enough that linear lookup doesn't matter.

Why vectors for arrays: with alists for tables, lists for arrays would be
ambiguous (is `(("a" . 1))` a table or a list of pairs?). Vectors keep the
two apart: `'()` is the empty table and `#()` the empty array. This matches
`(chun json)`, which also uses vectors for arrays and the symbol `null`.

Keys are always strings. This includes YAML (see D8).

## D2. Errors

Each parser reports failures by raising a condition and never returns `#f`.
Every condition is a `&format-error` (which is an `&error`). A parse error
is a `&parse-error` with `format`, `line` and `column`, all 1-based (the
column counts characters). The `&message` stays short, and the `&who` is
`"toml:3:5"`, so an uncaught error prints as
`Exception in toml:3:5: expected "="`. `format-error-report` gives the same
thing as a string. A serializer that gets a value its format can't represent
raises a `&serialize-error`.

Misusing the API (an unknown option, or a non-port where a port is
expected) raises an ordinary assertion violation, because that's a
programming error and not bad input.

## D3. Options are key/value arguments

R6RS has no keyword arguments, so options trail the input as alternating
symbols and values: `(csv-parse-string text 'delimiter #\tab 'header #t)`.
An unknown key is an error that lists the known keys. A dialect record
(`chez-csv`'s approach) was rejected because it needs one constructor per
format and makes the common case wordy.

## D4. Same API shape for every format

For each format `F`: `F-parse-string`, `F-parse-port`, `F-parse-file`,
`F-serialize-string`, `F-serialize-port`. Formats add only what they need:
CSV adds a streaming reader and writer, dotenv adds `dotenv-load!`.

## D5. R6RS source, Chez-specific in a few places

The libraries are plain Scheme with no FFI or C. They import `(chezscheme)`
for things R6RS lacks:

- `record-type-equal-procedure`, so that date records compare with `equal?`,
  and `record-writer`, so that they print readably;
- `getenv` / `putenv` for `dotenv-load!`.

<!-- chez-formats-bhx.3 -->
They also use Chez conveniences that a port would replace with a few lines
each: `format` and `fprintf` (including `~4,'0x`-style directives), `void`,
`remv`, and `port-position` on string output ports. Chez's `number->string`
writes subnormal flonums with a `|precision` suffix (`1e-310|45`), which
`flonum->decimal` in `(formats common)` removes.

All of this is part of every Chez build, so nothing native is needed.

Pitfall: Chez's optimizer folds `equal?` on two record constructions it can
see in the same expression, without calling the equal procedure. Values
from a parser are always built at run time, so the field-wise comparison
does apply to them.

## D6. Reading input: streaming where it helps

CSV, dotenv and TOML read the port one character at a time through a
`source` that tracks line and column. CSV hands rows out one at a time, so a
file of any size can be processed in constant memory. YAML reads the whole
document into a string first (see D9), up to a size limit. Files are read as
UTF-8 with no end-of-line translation, and each parser handles CRLF itself.

## D7. Test files run under chun and plain Chez

Tests are `*.test.ss` files using `(chun test)`. For plain Chez,
`tests/shim/chun/test.ss` supplies the same API, and `tests/run.ss` runs the
files and sets the exit status (`just test-chez`). The shim and test helpers
are `.ss` files so that chun and Akku, which install every `.sls` file in a
package, never install them.

## D8. YAML: schema, keys, duplicates, merge keys [owner]

Decided by the owner on 2026-12-13:

- **Core schema only (YAML 1.2).** `yes`, `no`, `on`, `off` are strings, and
  `0777` is the decimal integer 777. There is no YAML 1.1 mode.
- **Keys are always strings**, taken from the key's text (`1:` gives `"1"`).
  Values are still resolved to types. Complex keys (sequences or mappings as
  keys) are rejected with an error.
- **Duplicate keys are an error** that gives the key's position.
- **Merge keys (`<<`) are supported** as an extension: `<<: *base` or
  `<<: [*a, *b]` copies the merged mappings' entries in, and the mapping's
  own keys win. The README documents this as a YAML 1.1 extension.

## D9. dotenv dialect

<!-- chez-formats-sed.2 -->
There's no dotenv standard. This dialect follows the common core of the Node
`dotenv` / `dotenv-expand`, Ruby `dotenv` and docker compose dialects, and is
documented in the README. Choices where they differ:

- **Unknown escapes in double quotes are kept** (`"C:\dir"` stays
  `C:\dir`), as in Node. Raising an error would break Windows paths for little
  gain.
- **Single quotes are one line.** Only double-quoted values may span
  lines, as the brief asks. An unterminated single quote is caught at the
  end of its line instead of swallowing the rest of the file.
- **Keys may contain `.` and `-`** (docker compose allows them), but `$NAME`
  references may not, so that `$A-$B` and `${A-default}` read as in the
  shell.
- **What a `$NAME` reference sees:** the value the variable will really have.
  `dotenv-parse-*` takes earlier definitions in the file first and falls back
  to the environment. `dotenv-load!` without `'override` gives existing
  environment variables priority, because those are the values that survive
  loading.
- **Duplicate keys:** the last value wins, and the entry stays in its first
  position.
- **`#` starts a comment** at the start of an unquoted value or after
  whitespace. `a#b` is a value, `a #b` is `a` followed by a comment.
- **Serializer:** values made only of safe characters are written bare.
  Everything else is double-quoted, with `\ " $`, newline, carriage return
  and tab escaped, so that reading the file back never expands anything.
  Other control characters are written as they are inside the quotes; they
  read back unchanged. <!-- chez-formats-bhx.3 -->
- **Keys and `$NAME` references are ASCII** (`[A-Za-z_][A-Za-z0-9_.-]*`, no
  `.` or `-` in references), as shells and the other dialects accept.
- **`#` right after an expansion is text.** `$EMPTY#x` is `#x` even when
  `EMPTY` is empty: the comment rule looks at the source, not the output.

## D10. CSV dialect

<!-- chez-formats-sed.3 -->
- **A `"` inside an unquoted field is kept** (`5" tall`), as in Python and
  Excel, instead of being an error as strict RFC 4180 would have it. Text
  after a *closing* quote is still an error, because there the input is
  ambiguous.
- **CR, LF and CRLF all end a record.** Line breaks inside quoted fields are
  kept exactly as written.
- **Blank lines are rows** with one empty field (`#("")`), so a one-column
  file with empty values loses nothing. `'skip-blank-lines #t` drops them.
- **Header mode is strict:** a record must have as many fields as the
  header, and header names must be unique. Otherwise records would silently
  lose or invent fields.
- **The writer ends records with CRLF** by default, as RFC 4180 says, and
  `'newline "\n"` gives LF. It quotes only fields that need it.
- **Streaming:** `make-csv-reader` / `csv-read` / `csv-for-each` hold one row
  at a time. The whole-input `csv-parse-*` functions are built on them.
  Measured: 11.8 MB, 120,000 records with quoted multi-line fields, parsed
  into records in about 80 ms on an Apple Silicon laptop (Chez 10.4.1).

## D11. TOML

<!-- chez-formats-sed.4 -->
- **Conformance:** checked against the official toml-test suite (v2.2.0,
  the 1.0.0 file list: 205 valid and 474 invalid cases), vendored in
  `tests/fixtures/toml-test` under its MIT license. All of them pass, and
  every valid case also round-trips through the serializer.
- **The tree keeps how each table was made** (`header`, `implicit`,
  `dotted`, `inline`). TOML's "a table is defined once" rules depend on
  exactly that, and a plain alist can't record it. Lookups go through a
  hashtable per table, and the tree becomes alists at the end.
- **Inline tables and arrays become plain data as soon as they close**,
  which is what makes them impossible to extend later.
- **Integers are limited to 64 bits**, as the spec requires. Bigger literals
  are parse errors, and the serializer refuses them.
- **Fractional seconds** are kept to nanoseconds. Further digits are
  truncated, which the spec allows.
- **CRLF inside multi-line strings becomes LF.**
- **Serializer order:** entries keep their order. Tables and arrays of
  tables after the last plain value become `[headers]`. Any that come
  before a plain value are written inline, so reading the output back gives
  the same alist (`equal?`), not just the same set of keys. TOML has no null,
  so `null` is a serialize error.
- **Encoding:** `*-parse-file` reads UTF-8 strictly through a small decoder
  in `(formats common)`, because Chez's transcoder reports invalid bytes
  where it fills its buffer, not where they are. Invalid UTF-8 is a parse
  error at the bad byte's line and column (dotenv and CSV too).
- **Speed:** 1.3 MB with 4,000 array-of-tables entries parses in about 45 ms
  on an Apple Silicon laptop.

## D12. YAML subset

<!-- chez-formats-sed.5 -->
- **Checked against the YAML test suite** (`data-2022-01-17`, 402 cases,
  vendored under MIT in `tests/fixtures/yaml-test-suite`). Every case
  passes one property: an invalid input raises a parse error, and a valid
  input either gives exactly the suite's expected data or raises an
  "unsupported YAML feature" error. Results: 250 valid cases parsed, 58
  rejected as unsupported, and all 94 invalid inputs rejected. The 58 are
  explicit `?` keys (23), empty keys (9), collection or alias keys (9),
  `%TAG` (7) and non-core tags (10).
- **Why reject instead of approximate:** each of those features either needs
  a data model this library doesn't have (non-string keys, custom types) or
  is rare in config files. An error that names the feature is better than a
  guess.
- **Whole-input reading.** Indentation rules need lookahead across lines, so
  the parser walks a string, capped by `'max-size` (16 Mi characters by
  default). CRLF is normalized to LF first.
- **Limits** (all options): `'max-size`; `'max-depth` (512), which bounds
  collection nesting, counted through aliases; and `'max-nodes` (1,000,000),
  which bounds the node count with every alias expanded. Aliases share
  structure (`eq?`), so a "billion laughs" input would build little memory
  but make every later traversal exponential. The node count catches it at
  the alias that crosses the limit. Each anchored value's expanded size is
  memoized, so the check costs time linear in the document.
- **Tags never run code.** The seven core tags resolve or check a value.
  Every other tag is rejected and named.
- **Indentation:** tabs may separate tokens but never indent block
  structure. Lines that continue a flow collection or a quoted scalar must be
  indented more than the enclosing block, as the spec says. Some lenient
  parsers accept `key: [` with the closing `]` at column 0; this one doesn't.
- **Multi-document streams:** by default a stream must hold at most one
  document (zero gives `null`). `'all-documents #t` returns a vector of all
  documents, so code that expects one config can't silently get the first of
  several.
- **Serializer:** block style, two-space indentation, and sequences indented
  under their key. A string is written plain only when it reads back as the
  same string, and is double-quoted otherwise. Dates (from TOML) are written
  as strings. Anchors are never written; shared values are written out in
  full.
- **Speed:** a 1.1 MB one-line flow sequence parses in about 27 ms, and
  1.7 MB of block YAML (20,000 entries with block scalars) in about 52 ms.

## D13. Input limits found in review

<!-- chez-formats-bhx.3 -->
An independent review (bead chez-formats-bhx.3) fuzzed every parser and
found inputs that were slow rather than wrong. The fixes:

- **Number literals are at most 4096 characters** in TOML and YAML.
  `string->number` in Chez is superlinear in the digit count: 200,000 digits
  took 2 s, so a 16 MB YAML scalar could run for hours. TOML integers can't
  exceed 19 digits anyway, and no real float needs 4096. Longer number text
  is a parse error ("number is longer than 4096 characters"), not a string,
  so a value never silently changes type. In YAML the serializer quotes such
  a string so that it reads back as a string.
- **Error messages quote at most 40 characters of input**, so a huge token
  doesn't make a huge message.
- **Linear-time paths** for runs of spaces in YAML quoted scalars, runs of
  quotes closing a TOML multi-line string, many dotenv keys, and wide CSV
  headers.
- **Date and time constructors check their fields** (year 0–9999, a real
  day of the month, hour 0–23, minute 0–59, second 0–60, nanosecond below
  10^9, offset within ±23:59). A record that exists can always be written
  as RFC 3339 and read back unchanged. Parsers check the same ranges first
  and report a parse error.
- **The CSV writer rejects duplicate header names.** A repeated name dropped
  data and gave a file that header mode can't read back (D10).
- **The CSV writer quotes a field that starts with U+FEFF**, because the
  reader removes an unquoted BOM at the start of the input.
- **`[a: x]` counts toward `'max-depth`.** The one-pair mapping is a level,
  both when it's parsed and when an alias to it is measured.
