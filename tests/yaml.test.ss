;; chez-formats-sed.5
(import (chezscheme) (chun test) (formats common) (formats yaml)
        (formats-test support) (formats-test fuzz))

(define parse yaml-parse-string)

(describe "YAML: data model"
  (test "core schema scalars"
    (assert-equal
      `(("n1" . null) ("n2" . null) ("n3" . null) ("t" . #t) ("f" . #f)
        ("i" . 42) ("neg" . -7) ("oct" . 15) ("hex" . 255) ("lead" . 777)
        ("fl" . 1.5) ("exp" . 1000.0) ("dot" . 0.5) ("inf" . +inf.0) ("ninf" . -inf.0)
        ("yes" . "yes") ("no" . "no") ("on" . "on") ("s" . "hello world") ("q" . "42"))
      (parse "n1: ~\nn2: null\nn3:\nt: true\nf: False\ni: 42\nneg: -7\noct: 0o17\nhex: 0xff
lead: 0777\nfl: 1.5\nexp: 1e3\ndot: .5\ninf: .inf\nninf: -.Inf\nyes: yes\nno: no\non: on
s: hello world\nq: \"42\"\n")))
  (test "nan"
    (assert-true (nan? (cdar (parse "x: .nan")))))
  (test "keys are their source text"
    (assert-equal '(("1" . "a") ("true" . "b") ("null" . "c") ("~" . "d") ("k y" . "e"))
      (parse "1: a\ntrue: b\nnull: c\n~: d\n\"k y\": e\n")))
  (test "nested block collections, compact forms"
    (assert-equal
      '(("services" ("web" ("image" . "nginx") ("ports" . #("80:80" "443:443")))
                    ("db" ("image" . "postgres")))
        ("list" . #((("name" . "a") ("v" . 1)) (("name" . "b") ("v" . 2))))
        ("matrix" . #(#(1 2) #(3 4)))
        ("empty-map") ("empty-seq" . #()))
      (parse "services:
  web:
    image: nginx
    ports:
    - \"80:80\"
    - 443:443
  db:
    image: postgres
list:
  - name: a
    v: 1
  - name: b
    v: 2
matrix:
- - 1
  - 2
- [3, 4]
empty-map: {}
empty-seq: []
")))
  (test "flow collections"
    (assert-equal '(("a" . #(1 "two" #(3) (("k" . "v")))) ("b" ("x" . 1) ("y" . null)) ("c" . #((("p" . 1)))))
      (parse "a: [1, two, [3], {k: v}]\nb: {x: 1, y}\nc: [p: 1]\n")))
  (test "a GitHub Actions workflow"
    (assert-equal
      '(("name" . "CI")
        ("on" ("push" ("branches" . #("main"))) ("pull_request" . null))
        ("jobs" ("test" ("runs-on" . "${{ matrix.os }}")
                        ("strategy" ("matrix" ("os" . #("ubuntu-latest" "macos-latest"))))
                        ("steps" . #((("uses" . "actions/checkout@v4"))
                                     (("name" . "Run") ("run" . "just check\necho done\n")))))))
      (parse "name: CI
on:
  push:
    branches: [main]
  pull_request:
jobs:
  test:
    runs-on: ${{ matrix.os }}   # comment
    strategy:
      matrix:
        os: [ubuntu-latest, macos-latest]
    steps:
      - uses: actions/checkout@v4
      - name: Run
        run: |
          just check
          echo done
"))))

(describe "YAML: scalars"
  (test "block scalars and chomping"
    (assert-equal
      '(("lit" . "a\n  b\nc\n") ("fold" . "a b\nc\n") ("strip" . "x") ("keep" . "x\n\n") ("ind" . " lead\n"))
      (parse "lit: |\n  a\n    b\n  c\nfold: >\n  a\n  b\n\n  c\nstrip: |-\n  x\n\nkeep: |+\n  x\n\nind: |2\n   lead\n")))
  (test "quoted scalars, escapes and folding"
    (assert-equal '(("d" . "tab\t \"q\" é ☃ \x1F600;") ("s" . "it's") ("m" . "one two\nthree"))
      (parse "d: \"tab\\t \\\"q\\\" \\xe9 \\u2603 \\U0001F600\"\ns: 'it''s'\nm: \"one\n  two\n\n  three\"\n")))
  (test "multi-line plain scalars"
    (assert-equal '(("k" . "one two\nthree")) (parse "k: one\n  two\n\n  three\n")))
  (test "core tags"
    (assert-equal '(("a" . "42") ("b" . 7) ("c" . 3.0) ("d" . #t) ("e" . null) ("f") ("g" . #()))
      (parse "a: !!str 42\nb: !!int \"7\"\nc: !!float 3\nd: !!bool true\ne: !!null ''\nf: !!map\ng: !!seq\n"))))

(describe "YAML: anchors, aliases and merge keys"
  (test "aliases share the anchored value"
    (let ([doc (parse "base: &b {x: 1}\nuse: *b\nlist: [&s scalar, *s]\n")])
      (assert-equal '(("x" . 1)) (cdr (assoc "use" doc)))
      (assert-true (eq? (cdr (assoc "base" doc)) (cdr (assoc "use" doc))))
      (assert-equal '#("scalar" "scalar") (cdr (assoc "list" doc)))))
  (test "merge keys: explicit keys win, earlier merges win"
    (assert-equal
      '(("defaults" ("adapter" . "pg") ("host" . "localhost"))
        ("dev" ("database" . "dev") ("adapter" . "pg") ("host" . "dev.local"))
        ("multi" ("a" . 1) ("b" . 2)))
      (parse "defaults: &d\n  adapter: pg\n  host: localhost\ndev:\n  database: dev\n  <<: *d\n  host: dev.local
multi:\n  <<: [{a: 1}, {a: 9, b: 2}]\n")))
  (test "a quoted << is an ordinary key"
    (assert-equal '(("<<" . 1)) (parse "'<<': 1")))
  (test "a merge value must be mappings"
    (assert-equal "the value of << must be a mapping or a sequence of mappings"
      (error-message (lambda () (parse "a:\n  <<: 1\n"))))))

(describe "YAML: documents"
  (test "multi-document streams"
    (assert-equal '#((("a" . 1)) "text" null #(1))
      (parse "%YAML 1.2\n---\na: 1\n...\n--- text\n---\n--- [1]\n" 'all-documents #t)))
  (test "a single document is the default"
    (assert-equal '(("a" . 1)) (parse "---\na: 1\n...\n"))
    (assert-equal null (parse ""))
    (assert-equal null (parse "# only a comment\n"))
    (assert-equal "the input has 2 documents; pass 'all-documents #t to read them all"
      (error-message (lambda () (parse "a\n---\nb\n"))))))

(describe "YAML: unsupported features are named"
  (for-each
    (lambda (case)
      (test (cadr case)
        (assert-equal (string-append "unsupported YAML feature: " (cadr case))
          (error-message (lambda () (parse (car case)))))))
    '(("? complex\n: value\n" "explicit mapping keys (? key)")
      ("[a, b]: value\n" "collections or aliases as mapping keys")
      ("a: &x 1\n*x : value\n" "collections or aliases as mapping keys")
      (": value\n" "empty mapping keys")
      ("a: !custom value\n" "tag !custom")
      ("a: !!binary aGk=\n" "tag !!binary")
      ("a: !!set {x}\n" "tag !!set")
      ("%TAG ! tag:example.com,2000:\n---\na: 1\n" "%TAG directives"))))

(describe "YAML: limits"
  (define laughs
    "a: &a [lol, lol, lol, lol, lol, lol, lol, lol, lol]
b: &b [*a, *a, *a, *a, *a, *a, *a, *a, *a]
c: &c [*b, *b, *b, *b, *b, *b, *b, *b, *b]
d: &d [*c, *c, *c, *c, *c, *c, *c, *c, *c]
e: &e [*d, *d, *d, *d, *d, *d, *d, *d, *d]
f: &f [*e, *e, *e, *e, *e, *e, *e, *e, *e]
g: &g [*f, *f, *f, *f, *f, *f, *f, *f, *f]
h: &h [*g, *g, *g, *g, *g, *g, *g, *g, *g]
i: &i [*h, *h, *h, *h, *h, *h, *h, *h, *h]
")
  (test "billion laughs is stopped by max-nodes"
    (assert-equal "document has more than the 'max-nodes limit (1000000 nodes, aliases expanded)"
      (error-message (lambda () (parse laughs))))
    ;; the first *f on line 7 is where the count passes a million
    (assert-equal '(yaml 7 8) (error-position (lambda () (parse laughs)))))
  ;; 13 nodes: the mapping, 2 keys, [1, 2] (3), and [*a, *a] (1 + 3 + 3)
  (test "a smaller max-nodes"
    (assert-equal 'no-error (error-position (lambda () (parse "a: &a [1, 2]\nb: [*a, *a]\n" 'max-nodes 13))))
    (assert-equal '(yaml 2 9) (error-position (lambda () (parse "a: &a [1, 2]\nb: [*a, *a]\n" 'max-nodes 10)))))
  (test "max-depth counts through aliases"
    (assert-equal "nesting is deeper than the 'max-depth limit (512)"
      (error-message (lambda () (parse (string-append (make-string 600 #\[) (make-string 600 #\]))))))
    (assert-equal '(yaml 2 6)
      (error-position (lambda () (parse "a: &a [[[1]]]\nb: [[*a]]\n" 'max-depth 4)))))
  (test "max-size"
    (assert-equal "document is larger than the 'max-size limit (10 characters)"
      (error-message (lambda () (parse "a: 1\nb: 2\nc: 3\n" 'max-size 10))))
    (assert-equal '(yaml 2 3)
      (error-position (lambda () (yaml-parse-port (open-string-input-port "a: 1\nb: 2\nc: 3\n") 'max-size 7))))))

(describe "YAML: errors"
  (test "positions and messages"
    (for-each
      (lambda (case)
        (assert-equal (cadr case) (error-position (lambda () (parse (car case)))))
        (assert-equal (caddr case) (error-message (lambda () (parse (car case))))))
      '(("a: 1\na: 2\n" (yaml 2 1) "duplicate key \"a\"")
        ("a: 1\n  b: 2\n" (yaml 2 4) "a mapping can't start on this line")
        ("a:\n  - 1\n - 2\n" (yaml 3 2) "unexpected indentation")
        ("a: \"unterminated\n" (yaml 1 4) "unterminated quoted scalar")
        ("a: [1, 2\n" (yaml 1 4) "unterminated flow sequence")
        ("a: *nope\n" (yaml 1 4) "unknown alias *nope")
        ("\tkey: v\n" (yaml 1 1) "tabs can't be used for indentation")
        ("a: \"\\q\"\n" (yaml 1 5) "invalid escape \\q")
        ("a: !!int abc\n" (yaml 1 10) "\"abc\" is not a valid !!int")
        ("- a\nb: 1\n" (yaml 2 1) "expected the end of the document")))))

(describe "YAML: serializing"
  (test "block style output"
    (assert-equal
      "name: app\nversion: 1.5\nports:\n  - 80\n  - 443\nenv:\n  DEBUG: false\n  EMPTY: null\nservices:\n  - name: web\n    tags: []\n  - - nested\n    - list\nnone: {}\n"
      (yaml-serialize-string
        '(("name" . "app") ("version" . 1.5) ("ports" . #(80 443))
          ("env" ("DEBUG" . #f) ("EMPTY" . null))
          ("services" . #((("name" . "web") ("tags" . #())) #("nested" "list")))
          ("none")))))
  (test "strings that need quotes"
    (assert-equal
      "- \"true\"\n- \"123\"\n- \"\"\n- \" pad\"\n- \"a: b\"\n- \"x #y\"\n- \"line\\nbreak\"\n- \"---\"\n- \"- dash\"\n- plain text\n- \"null\"\n"
      (yaml-serialize-string '#("true" "123" "" " pad" "a: b" "x #y" "line\nbreak" "---" "- dash" "plain text" "null"))))
  (test "keys that need quotes"
    (assert-equal "\"<<\": 1\n\"\": 2\n\"a: b\": 3\n1: 4\n"
      (yaml-serialize-string '(("<<" . 1) ("" . 2) ("a: b" . 3) ("1" . 4)))))
  (test "documents"
    (assert-equal "---\na: 1\n---\nscalar\n"
      (yaml-serialize-string '#((("a" . 1)) "scalar") 'all-documents #t)))
  (test "round trips"
    (for-each
      (lambda (doc) (assert-equal doc (parse (yaml-serialize-string doc))))
      (list '() '#() "text" 42 null
            '(("a" . 1) ("b" . #(1 2.5 "x" #t null)) ("c" ("d" ("e" . #(#() ())))))
            '(("weird keys: yes" . "#hash") ("" . " ") ("~" . "~") ("tab\tkey" . "\t"))
            '(("multi" . "line one\nline two\n") ("unicode" . "日本語 ✓") ("ctl" . "\x0;\x7;"))
            '#((("k" . "v") ("l" . #(#(1) #(2)))) #((("x" . -0.0) ("y" . 1e21))))
            '(("<<" . "not a merge") ("-1" . "-1") ("..." . "...") ("? q" . "! bang")))))
  (test "serialize to a port"
    (assert-equal "a: 1\n"
      (call-with-string-output-port (lambda (p) (yaml-serialize-port '(("a" . 1)) p)))))
  (test "rejects what YAML can't represent"
    (for-each
      (lambda (bad)
        (assert-true (guard (c [(serialize-error? c) #t]) (yaml-serialize-string bad) #f)))
      (list 'sym 1/2 '(("a" . sym)) '#(#\c)))))

(describe "YAML: files"
  (test "parse a file with a BOM and CRLF"
    (let ([path (temp-file "a.yaml" "\xFEFF;a: 1\r\nb:\r\n  - x\r\n")])
      (assert-equal '(("a" . 1) ("b" . #("x"))) (yaml-parse-file path))
      (delete-file path)))
  (test "invalid UTF-8 is a parse error"
    (let ([path (format "~a/chez-formats-bad-~a.yaml" (or (getenv "TMPDIR") "/tmp") (random 1000000))])
      (call-with-port (open-file-output-port path (file-options no-fail))
        (lambda (p) (put-bytevector p #vu8(97 58 32 49 10 98 58 32 255 10))))
      (assert-equal '(yaml 2 4) (error-position (lambda () (yaml-parse-file path))))
      (delete-file path))))

(describe "YAML: fuzz"
  (test-timeout 120000 "random and truncated input parses or raises a format error"
    (fuzz-check (lambda (s) (parse s 'all-documents #t))
      '("a" "b c" ":" ": " "- " "-" "? " "  " "\n" "\t" "#" " #" "[" "]" "{" "}" "," "\"" "'" "\\"
        "|" ">" "|-" ">+" "&a " "*a" "!!str " "!x " "<<: " "---\n" "...\n" "%YAML 1.2\n" "1" ".5" "~" "é")
      '("a: 1\nb:\n  - x\n  - {k: [1, 'q', \"d\\n\"]}\nc: |\n  lit\n  eral\nd: &x\n  e: >-\n    fold\n    ed\nf: *x\n<<: *x\n---\n- - y\n"))))

;; chez-formats-bhx.3
(describe "YAML: review fixes"
  (test "subnormal floats round-trip as floats"
    (for-each
      (lambda (x)
        (assert-equal (list (cons "g" x)) (parse (yaml-serialize-string (list (cons "g" x))))))
      '(1e-310 5e-324)))
  (test "long whitespace runs in quoted scalars are linear"
    (let ([spaces (make-string 400000 #\space)])
      (assert-equal (string-append spaces "x") (parse (string-append "'" spaces "x'")))
      (assert-equal (string-append "a" spaces "x") (parse (string-append "\"a" spaces "x\"")))))
  (test "numbers longer than 4096 characters are an error"
    (assert-equal "number is longer than 4096 characters"
      (error-message (lambda () (parse (string-append "a: 1" (make-string 200000 #\0))))))
    ;; a quoted one is a string
    (let ([s (string-append "1" (make-string 5000 #\0))])
      (assert-equal (list (cons "a" s)) (parse (yaml-serialize-string (list (cons "a" s)))))))
  (test "[a: ...] pair mappings count toward 'max-depth"
    (assert-raises (parse "[a: [b: [c: 1]]]" 'max-depth 4))
    (assert-equal '#((("a" . #((("b" . 1)))))) (parse "[a: [b: 1]]" 'max-depth 4))))
