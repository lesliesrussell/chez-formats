;; chez-formats-sed.3
(import (chezscheme) (chun test) (formats common) (formats csv)
        (formats-test support) (formats-test fuzz))

(define parse csv-parse-string)

(describe "CSV: RFC 4180"
  ;; Section 2, rules 1-7, in order.
  (test "records are separated by line breaks"
    (assert-equal '#(#("aaa" "bbb" "ccc") #("zzz" "yyy" "xxx"))
      (parse "aaa,bbb,ccc\r\nzzz,yyy,xxx\r\n")))
  (test "the last record may lack a line break"
    (assert-equal '#(#("aaa" "bbb" "ccc") #("zzz" "yyy" "xxx"))
      (parse "aaa,bbb,ccc\r\nzzz,yyy,xxx")))
  (test "spaces are part of a field"
    (assert-equal '#(#(" a " "b ")) (parse " a ,b ")))
  (test "fields may be quoted"
    (assert-equal '#(#("aaa" "bbb" "ccc")) (parse "\"aaa\",\"bbb\",\"ccc\"")))
  (test "quoted fields hold line breaks, commas and doubled quotes"
    (assert-equal '#(#("aaa" "b\r\nbb" "ccc") #("zzz" "y,y" "x\"x"))
      (parse "\"aaa\",\"b\r\nbb\",\"ccc\"\r\nzzz,\"y,y\",\"x\"\"x\"")))
  (test "empty fields"
    (assert-equal '#(#("" "" "") #("" "x" "") #(""))
      (parse ",,\n,x,\n\"\"\n")))
  (test "a field that is only a quote"
    (assert-equal '#(#("\"" "\"\"")) (parse "\"\"\"\",\"\"\"\"\"\""))))

(describe "CSV: common practice"
  (test "LF, CRLF and CR line endings"
    (assert-equal '#(#("a") #("b") #("c") #("d")) (parse "a\nb\r\nc\rd\n")))
  (test "tab and semicolon delimiters"
    (assert-equal '#(#("a" "b,c") #("1" "2")) (parse "a\tb,c\n1\t2\n" 'delimiter #\tab))
    (assert-equal '#(#("a" "b,c")) (parse "a;\"b,c\"" 'delimiter #\;)))
  (test "byte order mark"
    (assert-equal '#(#("a" "b")) (parse "\xFEFF;a,b\n")))
  (test "a quote inside an unquoted field is kept"
    (assert-equal '#(#("5\" tall" "it's")) (parse "5\" tall,it's")))
  (test "ragged rows are allowed without a header"
    (assert-equal '#(#("a" "b") #("c")) (parse "a,b\nc\n")))
  (test "blank lines are rows with one empty field, or skipped on request"
    (assert-equal '#(#("a") #("") #("b")) (parse "a\n\nb\n"))
    (assert-equal '#(#("a") #("b")) (parse "a\n\r\n\nb\n\n" 'skip-blank-lines #t)))
  (test "empty input has no rows"
    (assert-equal '#() (parse ""))
    (assert-equal '#() (parse "\xFEFF;"))))

(describe "CSV: header records"
  (test "rows become records keyed by the header"
    (assert-equal '#((("name" . "Ada") ("born" . "1815")) (("name" . "Alan") ("born" . "1912")))
      (parse "name,born\nAda,1815\nAlan,1912\n" 'header #t)))
  (test "header only"
    (assert-equal '#() (parse "a,b\n" 'header #t)))
  (test "the reader exposes the header"
    (let ([r (make-csv-reader (open-string-input-port "a;b\n1;2\n") 'header #t 'delimiter #\;)])
      (assert-equal '#("a" "b") (csv-reader-header r))
      (assert-equal '(("a" . "1") ("b" . "2")) (csv-read r))
      (assert-true (eof-object? (csv-read r)))))
  (test "field count must match the header"
    (assert-equal '(csv 3 1) (error-position (lambda () (parse "a,b\n1,2\n3\n" 'header #t))))
    (assert-equal "record has 3 fields, the header has 2"
      (error-message (lambda () (parse "a,b\n1,2,3\n" 'header #t)))))
  (test "duplicate column names and missing header are errors"
    (assert-equal "duplicate column name \"a\"" (error-message (lambda () (parse "a,b,a\n" 'header #t))))
    (assert-equal '(csv 1 1) (error-position (lambda () (parse "" 'header #t))))))

(describe "CSV: streaming"
  (test "rows are read one at a time"
    (let* ([port (open-string-input-port "a,b\nc,d\ne,f\n")]
           [r (make-csv-reader port)])
      (assert-equal '#("a" "b") (csv-read r))
      ;; only the first row has been consumed from the port
      (assert-equal #\c (lookahead-char port))
      (assert-equal '#("c" "d") (csv-read r))))
  (test "csv-for-each"
    (let ([seen '()])
      (csv-for-each (lambda (rec) (set! seen (cons (cdr (assoc "x" rec)) seen)))
                    (open-string-input-port "x,y\n1,2\n3,4\n") 'header #t)
      (assert-equal '("3" "1") seen)))
  (test "writer"
    (let-values ([(port get) (open-string-output-port)])
      (let ([w (make-csv-writer port 'newline "\n")])
        (csv-write w '#("a" "b,c"))
        (csv-write w '#("1" "line\nbreak"))
        (assert-equal "a,\"b,c\"\n1,\"line\nbreak\"\n" (get)))))
  (test "record writer takes the header from the first record"
    (let-values ([(port get) (open-string-output-port)])
      (let ([w (make-csv-writer port 'header #t)])
        (csv-write w '(("x" . "1") ("y" . "2")))
        (csv-write w '(("y" . "4") ("x" . "3")))
        (assert-equal "x,y\r\n1,2\r\n3,4\r\n" (get)))))
  (test "record writer with a given header"
    (assert-equal "b;a\n2;1\n"
      (call-with-string-output-port
        (lambda (p)
          (let ([w (make-csv-writer p 'header '#("b" "a") 'delimiter #\; 'newline "\n")])
            (csv-write w '(("a" . "1") ("b" . "2")))))))))

(describe "CSV: errors"
  (test "unterminated quote points at the opening quote"
    (assert-equal '(csv 2 3) (error-position (lambda () (parse "a\nb,\"cd\nef"))))
    (assert-equal "unterminated quoted field" (error-message (lambda () (parse "\"")))))
  (test "text after a closing quote"
    (assert-equal '(csv 1 5) (error-position (lambda () (parse "\"ab\"c,d"))))
    (assert-equal '(csv 2 4) (error-position (lambda () (parse "x\n\"a\" ,b")))))
  (test "positions count lines inside quoted fields"
    (assert-equal '(csv 3 3) (error-position (lambda () (parse "\"a\r\nb\nc\"x")))))
  (test "bad options are programming errors, not format errors"
    (assert-true (guard (c [(and (assertion-violation? c) (not (format-error? c))) #t])
                   (parse "a" 'delimiter #\") #f))
    (assert-raises (parse "a" 'separator #\,))))

(describe "CSV: serializing"
  (test "quotes only when needed"
    (assert-equal "a,\"b,c\",\"d\"\"e\",\"f\ng\",\"h\ri\", sp \r\n"
      (csv-serialize-string '#(#("a" "b,c" "d\"e" "f\ng" "h\ri" " sp ")))))
  (test "records and delimiters"
    (assert-equal "a\tb\n1\t2\n"
      (csv-serialize-string '((("a" . "1") ("b" . "2"))) 'header #t 'delimiter #\tab 'newline "\n")))
  (test "round trips"
    (for-each
      (lambda (rows)
        (for-each
          (lambda (d) (assert-equal rows (parse (csv-serialize-string rows 'delimiter d) 'delimiter d)))
          '(#\, #\tab #\;)))
      '(#() #(#("")) #(#("a" "b") #("" "")) #(#("\"" "\"\"" "a,b;c\td") #("\r\n" "\n\r" "x"))
        #(#("üñî" "✓") #("" "")))))
  (test "record round trip"
    (let ([records '#((("k" . "v") ("n" . "1")) (("k" . "w,x") ("n" . "")))])
      (assert-equal records (parse (csv-serialize-string records 'header #t) 'header #t))))
  (test "serialize to a port"
    (assert-equal "a\n"
      (call-with-string-output-port (lambda (p) (csv-serialize-port '(#("a")) p 'newline "\n")))))
  (test "rejects what CSV can't represent"
    (for-each
      (lambda (bad)
        (assert-true (guard (c [(serialize-error? c) #t]) (csv-serialize-string bad) #f)))
      '(#(#()) #(#(1)) #(("a" "b")) 7))
    (assert-true
      (guard (c [(serialize-error? c) #t])
        (csv-serialize-string '((("a" . "1")) (("b" . "2"))) 'header #t) #f))))

(describe "CSV: files"
  (test "parse a file"
    (let ([path (temp-file "a.csv" "\xFEFF;a,b\r\n1,2\r\n")])
      (assert-equal '#((("a" . "1") ("b" . "2"))) (csv-parse-file path 'header #t))
      (delete-file path))))

(describe "CSV: fuzz"
  (test-timeout 60000 "random and truncated input parses or raises a format error"
    (fuzz-check parse '("a" "1" "," ";" "\t" "\"" "\"\"" "\n" "\r" "\r\n" " " "é" "\xFEFF;")
      '("a,\"b\"\"c\",d\r\n\"multi\nline\",,x\n"))
    (fuzz-check (lambda (s) (parse s 'header #t 'delimiter #\;))
      '("a" "b" ";" "\"" "\n" "\r\n")
      '("a;b\n1;\"2\"\n"))))

;; chez-formats-sed.4
(describe "CSV: encoding"
  (test "invalid UTF-8 in a file is a parse error at its position"
    (let ([path (format "~a/chez-formats-bad-~a.csv" (or (getenv "TMPDIR") "/tmp") (random 1000000))])
      (call-with-port (open-file-output-port path (file-options no-fail))
        (lambda (p) (put-bytevector p #vu8(97 44 98 10 99 44 255 10))))
      (assert-equal '(csv 2 3) (error-position (lambda () (csv-parse-file path))))
      (delete-file path))))

;; chez-formats-bhx.3
(describe "CSV: review fixes"
  (test "duplicate names in a written header are an error"
    (assert-raises (csv-serialize-string '((("a" . "1") ("a" . "2"))) 'header #t))
    (assert-raises (csv-serialize-string '() 'header '#("a" "b" "a"))))
  (test "a leading U+FEFF in a field is quoted and survives"
    (let ([rows '#(#("\xFEFF;x" "y") #("\xFEFF;" "z"))])
      (assert-equal rows (parse (csv-serialize-string rows)))))
  (test "wide headers are checked in linear time"
    (let ([names (list->vector (map (lambda (i) (format "c~a" i)) (iota 50000)))])
      (assert-equal 50000
        (vector-length (csv-reader-header
                         (make-csv-reader (open-string-input-port (csv-serialize-string (vector names)))
                           'header #t)))))))
