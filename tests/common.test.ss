;; chez-formats-sed.1
(import (chezscheme) (chun test) (formats common))

(define (source-of text) (make-source (open-string-input-port text)))

(describe "errors"
  (test "parse errors carry format, line, column and a short message"
    (let ([c (guard (c [#t c]) (raise-parse-error 'toml 3 5 "expected ~s" "="))])
      (assert-true (parse-error? c))
      (assert-true (format-error? c))
      (assert-true (error? c))
      (assert-equal 'toml (format-error-format c))
      (assert-equal 3 (parse-error-line c))
      (assert-equal 5 (parse-error-column c))
      (assert-equal "expected \"=\"" (condition-message c))
      (assert-equal "toml:3:5: expected \"=\"" (format-error-report c))))
  (test "serialize errors are format errors without a position"
    (let ([c (guard (c [#t c]) (raise-serialize-error 'csv "bad field ~s" 1))])
      (assert-true (serialize-error? c))
      (assert-false (parse-error? c))
      (assert-equal "csv: bad field 1" (format-error-report c)))))

(describe "null"
  (test "null is the symbol null"
    (assert-true (null-value? null))
    (assert-false (null-value? '()))
    (assert-false (null-value? #f))))

(describe "dates"
  ;; Built from run-time values: Chez folds equal? on two constructions it can
  ;; see, before the record type's equal procedure is consulted.
  (test "records compare with equal?"
    (let ([day (lambda (s) (make-local-date 2024 2 (string->number s)))])
      (assert-equal (day "29") (day "29"))
      (assert-false (equal? (day "29") (day "28")))))
  (test "format as RFC 3339"
    (let ([d (make-local-date 1979 5 27)] [t (make-local-time 7 32 0 0)])
      (assert-equal "1979-05-27" (datetime->string d))
      (assert-equal "07:32:00" (datetime->string t))
      (assert-equal "00:32:00.999999" (datetime->string (make-local-time 0 32 0 999999000)))
      (assert-equal "1979-05-27T07:32:00" (datetime->string (make-local-datetime d t)))
      (assert-equal "1979-05-27T07:32:00Z" (datetime->string (make-offset-datetime d t 0)))
      (assert-equal "1979-05-27T07:32:00-08:00"
                    (datetime->string (make-offset-datetime d t -480)))
      (assert-equal "1979-05-27T07:32:00+05:30"
                    (datetime->string (make-offset-datetime d t 330))))))

(describe "options"
  (test "defaults and overrides"
    (let ([o (parse-options 'x '(b 2) '((a . 1) (b . 0)))])
      (assert-equal 1 (option-ref o 'a))
      (assert-equal 2 (option-ref o 'b))))
  (test "unknown keys and odd lists are rejected"
    (assert-raises (parse-options 'x '(c 1) '((a . 1))))
    (assert-raises (parse-options 'x '(a) '((a . 1))))))

(describe "source"
  (test "tracks line and column"
    (let ([s (source-of "ab\ncd")])
      (assert-equal #\a (source-next! s))
      (assert-equal '(1 2) (list (source-line s) (source-column s)))
      (source-next! s)
      (source-next! s)
      (assert-equal '(2 1) (list (source-line s) (source-column s)))
      (assert-equal #\d (source-peek-at s 1))
      (assert-equal #\c (source-next! s))
      (assert-equal #\d (source-next! s))
      (assert-true (source-eof? s))
      (assert-true (eof-object? (source-peek-at s 3)))))
  (test "skips a byte order mark"
    (let ([s (source-of "\xFEFF;x")])
      (source-skip-bom! s)
      (assert-equal #\x (source-next! s))
      (assert-equal 2 (source-column s)))))
