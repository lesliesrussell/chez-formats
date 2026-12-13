;; chez-formats-sed.4
;; The official toml-test suite (TOML 1.0.0 files), vendored in
;; tests/fixtures/toml-test. Each valid/*.toml must parse to what its .json
;; says; each invalid/*.toml must raise a &parse-error.
(import (chezscheme) (chun test) (formats common) (formats toml) (formats-test json))

(define root "tests/fixtures/toml-test/")

(define files
  (call-with-input-file (string-append root "files-toml-1.0.0")
    (lambda (p)
      (let loop ([acc '()])
        (let ([line (get-line p)])
          (if (eof-object? line) (reverse acc) (loop (cons line acc))))))))

(define (suffix? s suf)
  (let ([n (string-length s)] [m (string-length suf)])
    (and (>= n m) (string=? (substring s (- n m) n) suf))))
(define (prefix? s pre)
  (and (>= (string-length s) (string-length pre))
       (string=? (substring s 0 (string-length pre)) pre)))

;; toml-test's JSON: leaves are {"type": T, "value": V}. Converts it to this
;; library's data model.
(define (leaf? v)
  (and (list? v) (= (length v) 2) (assoc "type" v) (assoc "value" v)
       (string? (cdr (assoc "type" v))) (string? (cdr (assoc "value" v)))))

(define (expected->value v)
  (cond
    [(leaf? v)
     (let ([type (cdr (assoc "type" v))] [text (cdr (assoc "value" v))])
       (cond
         [(string=? type "string") text]
         [(string=? type "integer") (string->number text)]
         [(string=? type "bool") (string=? text "true")]
         [(string=? type "float")
          (cond
            [(member text '("inf" "+inf")) +inf.0]
            [(string=? text "-inf") -inf.0]
            [(member text '("nan" "+nan" "-nan")) +nan.0]
            ;; "-0" must stay negative zero
            [else (let ([x (inexact (string->number text))])
                    (if (and (zero? x) (char=? (string-ref text 0) #\-)) -0.0 x))])]
         ;; The expected text is canonical RFC 3339; read it with the parser
         ;; and check that the kind of date matches the type tag.
         [else
          (let ([d (cdar (toml-parse-string (string-append "x = " text)))])
            (unless (cond
                      [(string=? type "datetime") (offset-datetime? d)]
                      [(string=? type "datetime-local") (local-datetime? d)]
                      [(string=? type "date-local") (local-date? d)]
                      [(string=? type "time-local") (local-time? d)]
                      [else #f])
              (errorf 'expected->value "type ~a does not match ~s" type text))
            d)]))]
    [(vector? v) (vector-map expected->value v)]
    [(list? v) (map (lambda (e) (cons (car e) (expected->value (cdr e)))) v)]
    [else (errorf 'expected->value "unexpected ~s" v)]))

;; NaN has no single bit pattern to compare.
(define (normalize-nan v)
  (cond
    [(pair? v) (cons (normalize-nan (car v)) (normalize-nan (cdr v)))]
    [(vector? v) (vector-map normalize-nan v)]
    [(and (flonum? v) (nan? v)) 'nan]
    [else v]))

;; JSON objects carry no order, so compare tables with sorted keys. NaN signs
;; are not compared.
(define (normalize v)
  (cond
    [(and (list? v) (for-all pair? v))
     (list-sort (lambda (a b) (string<? (car a) (car b)))
                (map (lambda (e) (cons (car e) (normalize (cdr e)))) v))]
    [(vector? v) (vector-map normalize v)]
    [(and (flonum? v) (nan? v)) 'nan]
    [else v]))

(define (strip-ext f) (substring f 0 (- (string-length f) 5)))

(describe "toml-test valid"
  (for-each
    (lambda (f)
      (when (and (prefix? f "valid/") (suffix? f ".toml"))
        (test f
          (let ([expected (car (json-read-file-all (string-append root (strip-ext f) ".json")))]
                [actual (toml-parse-file (string-append root f))])
            (assert-equal (normalize (expected->value expected)) (normalize actual))))))
    files))

(describe "toml-test invalid"
  (for-each
    (lambda (f)
      (when (prefix? f "invalid/")
        (test f
          (let ([outcome (guard (c [(parse-error? c) 'parse-error])
                           (toml-parse-file (string-append root f)))])
            (assert-equal 'parse-error outcome)))))
    files))

;; Round trip over every valid fixture: serializing a parsed document and
;; reading it back gives the same document, in the same order.
(describe "toml-test round trip"
  (for-each
    (lambda (f)
      (when (and (prefix? f "valid/") (suffix? f ".toml"))
        (test f
          (let ([doc (toml-parse-file (string-append root f))])
            (assert-equal (normalize-nan doc) (normalize-nan (toml-parse-string (toml-serialize-string doc))))))))
    files))
