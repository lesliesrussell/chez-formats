;; chez-formats-sed.5
;; The YAML test suite (data-2022-01-17), vendored in
;; tests/fixtures/yaml-test-suite. For every case:
;;   - an `error` case must raise a &parse-error;
;;   - a valid case must either give exactly the data in in.json, or raise
;;     an "unsupported YAML feature" error. Anything else (a different
;;     result, or another error) fails: the subset never silently misparses.
;; YAML_SUITE_SUMMARY=1 prints how many cases are supported.
(import (chezscheme) (chun test) (formats common) (formats yaml) (formats-test json))

(define root "tests/fixtures/yaml-test-suite/")

;; Case directories: ID, or ID/NN for cases with several variants.
(define cases
  (let loop ([dirs (list-sort string<? (directory-list root))] [acc '()])
    (if (null? dirs)
        (reverse acc)
        (let ([d (car dirs)])
          (cond
            [(file-exists? (string-append root d "/in.yaml")) (loop (cdr dirs) (cons d acc))]
            [(file-directory? (string-append root d))
             (loop (cdr dirs)
                   (append (reverse (map (lambda (sub) (string-append d "/" sub))
                                         (filter (lambda (sub) (file-exists? (string-append root d "/" sub "/in.yaml")))
                                                 (list-sort string<? (directory-list (string-append root d))))))
                           acc))]
            [else (loop (cdr dirs) acc)])))))

(define (case-file c name) (string-append root c "/" name))

(define (case-name c)
  (let ([f (case-file c "===")])
    (if (file-exists? f) (call-with-input-file f get-line) "")))

;; Compare without key order (JSON has none) and with numbers as flonums
;; (JSON writes 1e3 as 1000).
(define (normalize v)
  (cond
    [(and (list? v) (for-all pair? v))
     (list-sort (lambda (a b) (string<? (car a) (car b)))
                (map (lambda (e) (cons (car e) (normalize (cdr e)))) v))]
    [(vector? v) (vector-map normalize v)]
    [(number? v) (inexact v)]
    [else v]))

(define (prefix? s pre)
  (and (string? s) (>= (string-length s) (string-length pre))
       (string=? (substring s 0 (string-length pre)) pre)))

;; (ok . documents) or (error . message)
(define (outcome c)
  (guard (e [(parse-error? e) (cons 'error (condition-message e))])
    (cons 'ok (vector->list (yaml-parse-file (case-file c "in.yaml") 'all-documents #t)))))

(define supported 0)
(define unsupported 0)

(describe "yaml-test-suite"
  (for-each
    (lambda (c)
      (test (string-append c " " (case-name c))
        (let ([result (outcome c)])
          (cond
            [(file-exists? (case-file c "error"))
             (assert-equal 'error (car result))]
            [(eq? (car result) 'error)
             (assert-true (prefix? (cdr result) "unsupported YAML feature"))
             (set! unsupported (+ unsupported 1))]
            [(file-exists? (case-file c "in.json"))
             (assert-equal (map normalize (json-read-file-all (case-file c "in.json")))
                           (map normalize (cdr result)))
             (set! supported (+ supported 1))]
            [else (set! supported (+ supported 1))]))))
    cases)
  (test "summary"
    (when (getenv "YAML_SUITE_SUMMARY")
      (printf "YAML suite: ~a cases; ~a valid cases parsed, ~a rejected as unsupported~%"
              (length cases) supported unsupported))))
