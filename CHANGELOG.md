<!-- chez-formats-sed.6 -->
# Changelog

<!-- chez-formats-bhx.4 -->
## 0.1.0 (2026-12-13)

First release.

- `(formats toml)`: TOML 1.0 parser and an order-preserving serializer.
  Passes all toml-test 1.0.0 cases (205 valid, 474 invalid) and round-trips
  every valid one.
- `(formats dotenv)`: a documented `.env` dialect with expansion, multi-line
  double-quoted values, a serializer, and `dotenv-load!` (with an
  `'override` option).
- `(formats csv)`: RFC 4180 plus common practice. Configurable delimiter,
  header records, BOM, LF/CRLF/CR, and a streaming reader and writer.
- `(formats yaml)`: a YAML 1.2 subset with the core schema, merge keys,
  limits on size, depth and expanded node count, a serializer, and an error
  naming each unsupported feature. Checked against all 402 YAML test suite
  cases.
- `(formats common)`: `&parse-error` with line and column,
  `&serialize-error`, `null`, date and time records, and strict UTF-8 file
  reading.
