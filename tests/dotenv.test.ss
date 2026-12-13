;; chez-formats-sed.2
(import (chezscheme) (chun test) (formats common) (formats dotenv)
        (formats-test support) (formats-test fuzz))

;; No process environment, so results don't depend on the machine.
(define (no-env name) #f)
(define (parse text . options)
  (apply dotenv-parse-string text 'environment no-env options))

(describe "dotenv parsing"
  (test "plain assignments, comments and blank lines"
    (assert-equal '(("A" . "1") ("B_2" . "two words"))
      (parse "# comment\n\nA=1\n  B_2 = two words   \n")))
  (test "export prefix"
    (assert-equal '(("PATH_X" . "/bin") ("exporter" . "1") ("export" . "2"))
      (parse "export PATH_X=/bin\nexporter=1\nexport=2\n")))
  (test "empty values"
    (assert-equal '(("A" . "") ("B" . "") ("C" . ""))
      (parse "A=\nB=''\nC=\"\" # empty\n")))
  (test "inline comments need whitespace before #"
    (assert-equal '(("A" . "value") ("B" . "a#b") ("C" . ""))
      (parse "A=value # comment\nB=a#b\nC= # only a comment\n")))
  (test "single quotes are literal"
    (assert-equal '(("A" . "$HOME \\n # not a comment"))
      (parse "A='$HOME \\n # not a comment'")))
  (test "double quotes: escapes and multiline"
    (assert-equal '(("A" . "line1\nline2\ttab \"q\" \\ $ \\d") ("B" . "x\ny"))
      (parse "A=\"line1\\nline2\\ttab \\\"q\\\" \\\\ \\$ \\d\"\nB=\"x\ny\"\n")))
  (test "CRLF line endings, including inside quotes"
    (assert-equal '(("A" . "1") ("B" . "x\ny"))
      (parse "A=1\r\nB=\"x\r\ny\"\r\n")))
  (test "byte order mark"
    (assert-equal '(("A" . "1")) (parse "\xFEFF;A=1")))
  (test "keys with dots and dashes"
    (assert-equal '(("a.b-c" . "1")) (parse "a.b-c=1")))
  (test "duplicate keys keep their first position and last value"
    (assert-equal '(("A" . "3") ("B" . "2")) (parse "A=1\nB=2\nA=3\n"))))

(describe "dotenv expansion"
  (test "earlier definitions"
    (assert-equal '(("A" . "x") ("B" . "x-x/y") ("C" . "x"))
      (parse "A=x\nB=$A-${A}/y\nC=\"$A\"\n")))
  (test "unknown names expand to empty, lone $ is literal"
    (assert-equal '(("A" . "[] $ 5$"))
      (parse "A=[$NOPE] $ 5$\n")))
  (test "defaults"
    (assert-equal '(("E" . "") ("A" . "d1") ("B" . "d2") ("C" . "") ("D" . "fall back"))
      (parse "E=\nA=${NOPE:-d1}\nB=${NOPE-d2}\nC=${E-d3}\nD=${E:-fall back}\n")))
  (test "the environment is consulted after the file"
    (assert-equal '(("A" . "/home/me") ("HOME" . "mine") ("B" . "mine"))
      (dotenv-parse-string "A=$HOME\nHOME=mine\nB=$HOME"
        'environment (lambda (n) (and (string=? n "HOME") "/home/me")))))
  (test "expansion can be turned off"
    (assert-equal '(("A" . "$B ${C}")) (parse "A=$B ${C}" 'expand #f)))
  (test "no expansion in single quotes or escaped dollars"
    (assert-equal '(("A" . "$X") ("B" . "$X"))
      (parse "A='$X'\nB=\"\\$X\""))))

(describe "dotenv errors"
  (test "positions"
    (assert-equal '(dotenv 2 2) (error-position (lambda () (parse "A=1\nB\n"))))
    (assert-equal '(dotenv 1 1) (error-position (lambda () (parse "=1"))))
    (assert-equal '(dotenv 1 1) (error-position (lambda () (parse "1A=1"))))
    (assert-equal '(dotenv 1 6) (error-position (lambda () (parse "A=\"x\"y"))))
    (assert-equal '(dotenv 1 5) (error-position (lambda () (parse "A='x"))))
    (assert-equal '(dotenv 2 3) (error-position (lambda () (parse "\nA=\"abc"))))
    (assert-equal '(dotenv 1 6) (error-position (lambda () (parse "A=${B"))))
    (assert-equal '(dotenv 1 5) (error-position (lambda () (parse "A=${}")))))
  (test "messages are short"
    (assert-equal "unterminated double-quoted value"
      (error-message (lambda () (parse "A=\"abc"))))
    (assert-equal "expected = after A" (error-message (lambda () (parse "A B"))))))

(describe "dotenv serializing"
  (test "plain and quoted values"
    (assert-equal "A=1\nB=\"two words\"\nC=\"a\\\"b\\\\c\\$d\\ne\"\nD=\"\"\n"
      (dotenv-serialize-string '(("A" . "1") ("B" . "two words") ("C" . "a\"b\\c$d\ne") ("D" . "")))))
  (test "round trips"
    (for-each
      (lambda (alist) (assert-equal alist (parse (dotenv-serialize-string alist))))
      '(()
        (("A" . "1") ("B" . ""))
        (("A" . "  padded  ") ("B" . "#hash") ("C" . "'q'") ("D" . "\"dq\""))
        (("A" . "$HOME ${X:-y}") ("B" . "back\\slash \\n") ("C" . "\r\n\t multi\nline"))
        (("a.b" . "x=y") ("u" . "üñî ✓")))))
  (test "serialize to a port"
    (assert-equal "A=1\n"
      (call-with-string-output-port (lambda (p) (dotenv-serialize-port '(("A" . "1")) p)))))
  (test "rejects what dotenv can't represent"
    (for-each
      (lambda (bad)
        (assert-true (guard (c [(serialize-error? c) #t]) (dotenv-serialize-string bad) #f)))
      '((("1A" . "x")) (("A B" . "x")) (("A" . 1)) (("" . "x")) ("A") 5))))

(describe "dotenv files and load!"
  (test "parse a file"
    (let ([path (temp-file "a.env" "A=1\nB='2'\n")])
      (assert-equal '(("A" . "1") ("B" . "2")) (dotenv-parse-file path 'environment no-env))
      (delete-file path)))
  (test "load! keeps existing variables unless told to override"
    (let ([path (temp-file "b.env"
                  "CHEZ_FORMATS_NEW=new\nCHEZ_FORMATS_OLD=file\nCHEZ_FORMATS_REF=$CHEZ_FORMATS_OLD\n")])
      (putenv "CHEZ_FORMATS_OLD" "existing")
      (dotenv-load! path)
      (assert-equal "new" (getenv "CHEZ_FORMATS_NEW"))
      (assert-equal "existing" (getenv "CHEZ_FORMATS_OLD"))
      ;; references see the value the variable really has after loading
      (assert-equal "existing" (getenv "CHEZ_FORMATS_REF"))
      (dotenv-load! path 'override #t)
      (assert-equal "file" (getenv "CHEZ_FORMATS_OLD"))
      (delete-file path))))

(describe "dotenv fuzz"
  (test-timeout 60000 "random and truncated input parses or raises a format error"
    (fuzz-check parse
      '("A" "b" "_" "1" "=" " " "\t" "\n" "\r" "#" "'" "\"" "\\" "$" "{" "}" ":-" "-"
        "export " "." "é")
      '("export A=1 # c\nB='x y'\nC=\"m\\nl\n$A ${B:-d}\"\r\n# end\n"))))

;; chez-formats-sed.4
(describe "dotenv encoding"
  (test "invalid UTF-8 in a file is a parse error at its position"
    (let ([path (format "~a/chez-formats-bad-~a.env" (or (getenv "TMPDIR") "/tmp") (random 1000000))])
      (call-with-port (open-file-output-port path (file-options no-fail))
        (lambda (p) (put-bytevector p #vu8(65 61 49 10 66 61 192 175 10))))
      (assert-equal '(dotenv 2 3) (error-position (lambda () (dotenv-parse-file path))))
      (delete-file path))))

;; chez-formats-bhx.3
(describe "dotenv: review fixes"
  (test "# after an empty expansion is not a comment"
    (assert-equal '(("E" . "") ("K" . "#frag") ("L" . "a#frag"))
      (parse "E=\nK=$E#frag\nL=a$E#frag\n")))
  (test "keys and names are ASCII"
    (assert-raises (parse "é=1"))
    (assert-raises (parse "A٣=1"))
    (assert-raises (dotenv-serialize-string '(("é" . "1")))))
  (test "many keys are linear"
    (let ([text (apply string-append (map (lambda (i) (format "K~a=~a\n" i i)) (iota 50000)))])
      (assert-equal 50000 (length (parse text))))))
