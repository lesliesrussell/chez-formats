;; chez-formats-sed.4
(import (chezscheme) (chun test) (formats common) (formats toml)
        (formats-test support) (formats-test fuzz))

(define parse toml-parse-string)
(define (date y m d) (make-local-date y m d))
(define (clock h mi s ns) (make-local-time h mi s ns))

;; chun's own manifest, as `chun init` writes it plus the README's optional parts.
(define chun-toml "[package]
name = \"hello\"
version = \"0.1.0\"
# Program run by `chun run` and compiled by `chun build`.
entry = \"src/main.ss\"
# Directories searched for libraries: (a b c) is found at <dir>/a/b/c.sls.
libs = [\"src\"]

[dependencies]
some-package = \"^1.2.0\"   # npm-style ranges: ^ ~ >= < = || *

[registry]                # optional: use a different package index
index = \"https://example.org/Akku-index.scm\"   # URL or path (relative to the project)
key = \"keys/mirror.gpg\"                        # OpenPGP key that signs that index
")

(describe "TOML: chun.toml"
  (test "parses chun's manifest"
    (assert-equal
      '(("package" ("name" . "hello") ("version" . "0.1.0") ("entry" . "src/main.ss")
                   ("libs" . #("src")))
        ("dependencies" ("some-package" . "^1.2.0"))
        ("registry" ("index" . "https://example.org/Akku-index.scm") ("key" . "keys/mirror.gpg")))
      (parse chun-toml)))
  (test "parses this repository's chun.toml file"
    (let ([doc (toml-parse-file "chun.toml")])
      (assert-equal "chez-formats" (cdr (assoc "name" (cdr (assoc "package" doc)))))
      (assert-equal '#("src" "tests/lib") (cdr (assoc "libs" (cdr (assoc "package" doc))))))))

(describe "TOML: data model"
  (test "scalars"
    (assert-equal
      `(("s" . "a\tb") ("l" . "C:\\x") ("i" . -17) ("h" . 255) ("o" . 8) ("b" . 5)
        ("big" . 9223372036854775807) ("f" . 6.25) ("e" . 5e22) ("t" . #t) ("n" . #f)
        ("inf" . +inf.0) ("ninf" . -inf.0))
      (parse "s = \"a\\tb\"\nl = 'C:\\x'\ni = -17\nh = 0xff\no = 0o10\nb = 0b101
big = 9_223_372_036_854_775_807\nf = 625e-2\ne = 5e+22\nt = true\nn = false
inf = inf\nninf = -inf\n")))
  (test "nan"
    (assert-true (nan? (cdar (parse "x = nan"))))
    (assert-true (nan? (cdar (parse "x = -nan")))))
  (test "dates and times"
    (let ([doc (parse "odt = 1979-05-27T07:32:00-08:00\nodt2 = 1979-05-27 07:32:00.5Z
ldt = 1979-05-27T00:32:00.999999\nld = 1979-05-27\nlt = 07:32:00\n")])
      (assert-equal (make-offset-datetime (date 1979 5 27) (clock 7 32 0 0) -480)
                    (cdr (assoc "odt" doc)))
      (assert-equal (make-offset-datetime (date 1979 5 27) (clock 7 32 0 500000000) 0)
                    (cdr (assoc "odt2" doc)))
      (assert-equal (make-local-datetime (date 1979 5 27) (clock 0 32 0 999999000))
                    (cdr (assoc "ldt" doc)))
      (assert-equal (date 1979 5 27) (cdr (assoc "ld" doc)))
      (assert-equal (clock 7 32 0 0) (cdr (assoc "lt" doc)))))
  (test "tables keep document order; arrays are vectors"
    (assert-equal
      '(("z" . 1) ("arr" . #(#(1 2) #("x"))) ("empty" . #()) ("a" ("y" . 2) ("b" ("c" . 3))))
      (parse "z = 1\narr = [[1, 2], [\"x\"]]\nempty = []\n[a]\ny = 2\n[a.b]\nc = 3\n"
        )))
  (test "dotted keys, inline tables, arrays of tables"
    (assert-equal
      '(("site" ("google" ("com" . #t))) ("point" ("x" . 1) ("y" ("z" . 2)))
        ("products" . #((("name" . "Hammer")) () (("name" . "Nail")))))
      (parse "site.\"google\".com = true\npoint = { x = 1, y.z = 2 }
[[products]]\nname = \"Hammer\"\n[[products]]\n[[products]]\nname = \"Nail\"\n")))
  (test "multi-line strings"
    (assert-equal '(("a" . "one\ntwo") ("b" . "joined words") ("c" . "raw \\n\n") ("d" . "q\"\""))
      (parse "a = \"\"\"\none\r\ntwo\"\"\"\nb = \"\"\"joined \\\n   words\"\"\"\nc = '''raw \\n\n'''\nd = \"\"\"q\"\"\"\"\"\n"))))

(describe "TOML: errors"
  (test "positions"
    (assert-equal '(toml 2 5) (error-position (lambda () (parse "a = 1\nb = \n"))))
    (assert-equal '(toml 2 1) (error-position (lambda () (parse "a = 1\na = 2"))))
    (assert-equal '(toml 3 1) (error-position (lambda () (parse "[t]\nx = 1\n[t]\n"))))
    (assert-equal '(toml 1 5) (error-position (lambda () (parse "a = 01"))))
    (assert-equal '(toml 1 7) (error-position (lambda () (parse "a = 1 b"))))
    (assert-equal '(toml 1 5) (error-position (lambda () (parse "a = \"abc"))))
    (assert-equal '(toml 1 7) (error-position (lambda () (parse "a = \"\\q\"")))))
  (test "messages"
    (assert-equal "a is already defined" (error-message (lambda () (parse "a = 1\na = 2"))))
    (assert-equal "table t is already defined" (error-message (lambda () (parse "[t]\n[t]"))))
    (assert-equal "invalid number \"9223372036854775808\""
      (error-message (lambda () (parse "a = 9223372036854775808"))))
    (assert-equal "invalid date or time \"2023-02-29\""
      (error-message (lambda () (parse "a = 2023-02-29"))))
    (assert-equal "invalid escape \\q" (error-message (lambda () (parse "a = \"\\q\""))))
    (assert-equal "control character U+0001 in string"
      (error-message (lambda () (parse "a = \"\x1;\""))))))

(describe "TOML: serializing"
  (test "plain values, tables and arrays of tables"
    (assert-equal "title = \"T\"\nn = [1, 2.5, true, \"s\"]\n\n[owner]\nname = \"Tom\"\n\n[[p]]\nx = 1\n\n[[p]]\nx = 2\n"
      (toml-serialize-string
        '(("title" . "T") ("n" . #(1 2.5 #t "s")) ("owner" ("name" . "Tom")) ("p" . #((("x" . 1)) (("x" . 2))))))))
  (test "a table before a plain value is written inline, keeping order"
    (assert-equal "t = { a = 1, \"b c\" = {} }\nx = 2\n"
      (toml-serialize-string '(("t" ("a" . 1) ("b c")) ("x" . 2)))))
  (test "floats, dates and escapes"
    (assert-equal
      "a = 3.0\nb = inf\nc = -inf\nd = nan\ne = 1e21\nf = 1979-05-27T07:32:00-08:00\ng = \"q\\\"\\\\\\n\\u0001\"\n"
      (toml-serialize-string
        `(("a" . 3.0) ("b" . +inf.0) ("c" . -inf.0) ("d" . +nan.0) ("e" . 1e21)
          ("f" . ,(make-offset-datetime (date 1979 5 27) (clock 7 32 0 0) -480))
          ("g" . "q\"\\\n\x1;")))))
  (test "round trips"
    (for-each
      (lambda (doc) (assert-equal doc (parse (toml-serialize-string doc))))
      (list '()
            '(("a" . 1) ("b" ("c" . #())))
            '(("" . "empty key") ("ü" . "ñ") ("a.b" . "dot") ("x" ("y" ("z" . -0.0))))
            '(("arr" . #((("a" . 1)) (("b" ("c" . 2))))) ("t" ("k" . #(#() #(1)))))
            '(("m" . "line\nbreak\ttab\r") ("i" . -9223372036854775808))
            `(("d" . ,(make-local-datetime (date 2026 12 13) (clock 23 59 60 123000000)))
              ("t" . ,(clock 0 0 0 1))))))
  (test "serialize to a port"
    (assert-equal "a = 1\n"
      (call-with-string-output-port (lambda (p) (toml-serialize-port '(("a" . 1)) p)))))
  (test "rejects what TOML can't represent"
    (for-each
      (lambda (bad)
        (assert-true (guard (c [(serialize-error? c) #t]) (toml-serialize-string bad) #f)))
      (list '(("a" . null)) '(("a" . 1/2)) '(("a" . sym)) '#(1) "str"
            '(("a" . 9223372036854775808)) '(("a" . #(1 null)))))))

(describe "TOML: files"
  (test "parse a file with a BOM and CRLF"
    (let ([path (temp-file "a.toml" "\xFEFF;a = 1\r\n[t]\r\nb = \"x\"\r\n")])
      (assert-equal '(("a" . 1) ("t" ("b" . "x"))) (toml-parse-file path))
      (delete-file path)))
  (test "invalid UTF-8 in a file is a parse error"
    (let ([path (format "~a/chez-formats-bad-~a.toml" (or (getenv "TMPDIR") "/tmp") (random 1000000))])
      (call-with-port (open-file-output-port path (file-options no-fail))
        (lambda (p) (put-bytevector p #vu8(97 32 61 32 34 255 34 10))))
      (assert-equal '(toml 1 6) (error-position (lambda () (toml-parse-file path))))
      (delete-file path))))

(describe "TOML: fuzz"
  (test-timeout 120000 "random and truncated input parses or raises a format error"
    (fuzz-check parse
      '("a" "b.c" "\"k\"" "'k'" " " "=" "\n" "\r\n" "[" "]" "[[" "]]" "{" "}" "," "#"
        "\"" "'" "\"\"\"" "'''" "\\" "\\u00e9" "1" "0x1F" "1_0" "1.5" "e" "-" "+" "inf" "nan"
        "true" "1979-05-27" "T" "07:32:00" "Z" ".5" "\t")
      (list chun-toml
            "a = [1, 2, # c\n 3,]\nb = { x = 1, y.z = 'q' }\n[[t]]\nd = 1979-05-27 07:32:00.5-08:00\ns = \"\"\"\nm\\\n  l\"\"\"\n"))))

;; chez-formats-bhx.3
(describe "TOML: review fixes"
  (test "subnormal floats round-trip"
    (for-each
      (lambda (x)
        (assert-equal (list (cons "g" x)) (parse (toml-serialize-string (list (cons "g" x))))))
      '(1e-310 5e-324 -2.2250738585072014e-308)))
  (test "a long run of quotes in a multi-line string fails fast"
    (assert-equal "too many quotes at the end of a multi-line string"
      (error-message (lambda () (parse (string-append "a = \"\"\"x" (make-string 40000 #\")))))))
  (test "number literals longer than 4096 characters are rejected quickly"
    (assert-equal "number is longer than 4096 characters"
      (error-message (lambda () (parse (string-append "a = 1" (make-string 200000 #\0)))))))
  (test "error messages abbreviate the offending token"
    (assert-true
      (< (string-length (error-message (lambda () (parse (string-append "a = 1" (make-string 1000 #\x))))))
         100))))
