;; chez-formats-sed.4
;; A small JSON reader for test fixtures (toml-test's expected output, the
;; YAML test suite's in.json). Objects become alists, arrays vectors, null
;; the symbol null. Numbers become exact integers or flonums. Reads several
;; top-level values from one input (YAML multi-document fixtures).
(library (formats-test json)
  (export json-read-all json-read-file-all)
  (import (chezscheme))

  (define (json-read-file-all path)
    (call-with-port
      (open-file-input-port path (file-options) (buffer-mode block)
        (make-transcoder (utf-8-codec) (eol-style none)))
      json-read-all))

  (define (json-read-all port)
    (define (fail what) (errorf 'json "~a at position ~a" what (port-position port)))
    (define (peek) (lookahead-char port))
    (define (next!) (get-char port))
    (define (skip-ws!)
      (when (and (char? (peek)) (char-whitespace? (peek))) (next!) (skip-ws!)))
    (define (expect! c) (unless (eqv? (next!) c) (fail (format "expected ~a" c))))
    (define (literal! word v)
      (string-for-each (lambda (c) (expect! c)) word)
      v)
    (define (hex4)
      (let* ([a (next!)] [b (next!)] [c (next!)] [d (next!)] [s (string a b c d)])
        (or (string->number s 16) (fail "bad \\u escape"))))
    (define (string!)
      (expect! #\")
      (let-values ([(out get) (open-string-output-port)])
        (let loop ()
          (let ([c (next!)])
            (cond
              [(eof-object? c) (fail "unterminated string")]
              [(char=? c #\") (get)]
              [(char=? c #\\)
               (let ([e (next!)])
                 (case e
                   [(#\n) (put-char out #\newline)]
                   [(#\t) (put-char out #\tab)]
                   [(#\r) (put-char out #\return)]
                   [(#\b) (put-char out #\backspace)]
                   [(#\f) (put-char out #\page)]
                   [(#\u)
                    (let ([n (hex4)])
                      (if (<= #xD800 n #xDBFF)
                          (begin (expect! #\\) (expect! #\u)
                                 (let ([lo (hex4)])
                                   (put-char out (integer->char
                                                   (+ #x10000 (* (- n #xD800) #x400) (- lo #xDC00))))))
                          (put-char out (integer->char n))))]
                   [else (put-char out e)]))
               (loop)]
              [else (put-char out c) (loop)])))))
    (define (number!)
      (let loop ([acc '()])
        (let ([c (peek)])
          (if (and (char? c) (or (char-numeric? c) (memv c '(#\- #\+ #\. #\e #\E))))
              (loop (cons (next!) acc))
              (let* ([text (list->string (reverse acc))] [x (string->number text)])
                (unless x (fail "bad number"))
                (if (exists (lambda (c) (memv c '(#\. #\e #\E))) (string->list text)) (inexact x) x))))))
    (define (value!)
      (skip-ws!)
      (let ([c (peek)])
        (cond
          [(eqv? c #\{)
           (next!) (skip-ws!)
           (if (eqv? (peek) #\})
               (begin (next!) '())
               (let loop ([acc '()])
                 (skip-ws!)
                 (let ([k (string!)])
                   (skip-ws!) (expect! #\:)
                   (let ([acc (cons (cons k (value!)) acc)])
                     (skip-ws!)
                     (case (next!)
                       [(#\,) (loop acc)]
                       [(#\}) (reverse acc)]
                       [else (fail "expected , or }")])))))]
          [(eqv? c #\[)
           (next!) (skip-ws!)
           (if (eqv? (peek) #\])
               (begin (next!) '#())
               (let loop ([acc '()])
                 (let ([acc (cons (value!) acc)])
                   (skip-ws!)
                   (case (next!)
                     [(#\,) (loop acc)]
                     [(#\]) (list->vector (reverse acc))]
                     [else (fail "expected , or ]")]))))]
          [(eqv? c #\") (string!)]
          [(eqv? c #\t) (literal! "true" #t)]
          [(eqv? c #\f) (literal! "false" #f)]
          [(eqv? c #\n) (literal! "null" 'null)]
          [else (number!)])))
    (let loop ([acc '()])
      (skip-ws!)
      (if (eof-object? (peek))
          (reverse acc)
          (loop (cons (value!) acc))))))
