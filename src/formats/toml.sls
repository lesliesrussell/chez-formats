;; chez-formats-sed.4
;; (formats toml): TOML 1.0.
;;
;; Data model (see README):
;;   table           alist (("key" . value) ...) in document order
;;   array           vector (an array of tables is a vector of alists)
;;   string          string
;;   integer         exact integer (64-bit range)
;;   float           flonum, including +inf.0 -inf.0 +nan.0
;;   boolean         #t / #f
;;   offset date-time, local date-time, local date, local time:
;;                   records from (formats common)
;;
;; The parser reads one character at a time. While parsing, tables are
;; mutable `tbl` records that remember how they were created, which is what
;; TOML's "defined once" rules depend on. They become alists at the end.
(library (formats toml)
  (export toml-parse-string toml-parse-port toml-parse-file
          toml-serialize-string toml-serialize-port)
  (import (chezscheme) (formats common))

  ;; ------------------------------------------------------------ the tree

  ;; KIND is how the table came to exist:
  ;;   root      the document
  ;;   header    defined by [a.b]
  ;;   implicit  created as the parent of a header ([a.b] creates a)
  ;;   dotted    created by a dotted key (a.b = 1 creates a)
  ;;   inline    { ... }, closed once parsed
  (define-record-type tbl
    (fields (mutable kind) (mutable entries) index)
    (protocol (lambda (new) (lambda (kind) (new kind '() (make-hashtable string-hash string=?))))))

  ;; An array of tables, from [[a]] headers. TABLES is newest first.
  (define-record-type aot (fields (mutable tables)))

  ;; The value of KEY, or `absent` (not #f: #f is a TOML value).
  (define absent (list 'absent))
  (define (absent? v) (eq? v absent))
  (define (tbl-ref t key) (hashtable-ref (tbl-index t) key absent))

  (define (tbl-set! t key value)
    (hashtable-set! (tbl-index t) key value)
    (tbl-entries-set! t (cons key (tbl-entries t))))

  ;; Converts the parse tree to plain data.
  (define (finish v)
    (cond
      [(tbl? v)
       (let ([index (tbl-index v)])
         (map (lambda (k) (cons k (finish (hashtable-ref index k #f))))
              (reverse (tbl-entries v))))]
      [(aot? v) (list->vector (map finish (reverse (aot-tables v))))]
      [else v]))

  ;; ------------------------------------------------------------- entry points

  (define (toml-parse-string text)
    (toml-parse-port (open-string-input-port text)))

  (define (toml-parse-file path)
    (call-with-input-file/utf8 path toml-parse-port))

  (define (toml-parse-port port)
    (let ([s (make-source port)])
      (with-decoding-errors 'toml
        (lambda () (list (source-line s) (source-column s)))
        (lambda () (finish (parse-document s))))))

  ;; ------------------------------------------------------------------ parser

  (define (parse-document s)
    (define root (make-tbl 'root))
    (define current root)

    (define (fail message . args)
      (apply raise-parse-error 'toml (source-line s) (source-column s) message args))
    (define (peek) (source-peek s))
    (define (peek-at k) (source-peek-at s k))
    (define (next!) (source-next! s))
    (define (at? c) (eqv? (peek) c))
    (define (expect! c what)
      (if (at? c) (next!) (fail "expected ~a" what)))

    (define (ws? c) (memv c '(#\space #\tab)))
    (define (skip-ws!) (when (ws? (peek)) (next!) (skip-ws!)))

    ;; Control characters other than tab are not allowed in strings or comments.
    (define (control? c)
      (let ([n (char->integer c)])
        (and (not (= n 9)) (or (< n 32) (= n 127)))))

    (define (newline-ahead?)
      (or (at? #\newline) (and (at? #\return) (eqv? (peek-at 1) #\newline))))

    ;; Consumes LF or CRLF.
    (define (newline!)
      (cond
        [(at? #\newline) (next!)]
        [(and (at? #\return) (eqv? (peek-at 1) #\newline)) (next!) (next!)]
        [else (fail "expected a newline")]))

    (define (skip-comment!)
      (when (at? #\#)
        (next!)
        (let loop ()
          (let ([c (peek)])
            (unless (or (eof-object? c) (newline-ahead?))
              (when (control? c) (fail "control character U+~4,'0x in comment" (char->integer c)))
              (next!)
              (loop))))))

    ;; After a key/value pair or a header: spaces, a comment, then a newline.
    (define (end-of-line!)
      (skip-ws!)
      (skip-comment!)
      (unless (eof-object? (peek))
        (if (newline-ahead?)
            (newline!)
            (fail "expected the end of the line, found ~s" (peek)))))

    ;; Inside arrays: whitespace, newlines and comments.
    (define (skip-ws-newlines-comments!)
      (skip-ws!)
      (cond
        [(newline-ahead?) (newline!) (skip-ws-newlines-comments!)]
        [(at? #\#) (skip-comment!) (skip-ws-newlines-comments!)]))

    ;; ---- keys

    (define (bare-key-char? c)
      (and (char? c)
           (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)
               (char=? c #\_) (char=? c #\-))))

    (define (simple-key)
      (cond
        [(at? #\")
         (when (and (eqv? (peek-at 1) #\") (eqv? (peek-at 2) #\"))
           (fail "multi-line strings can't be keys"))
         (basic-string)]
        [(at? #\')
         (when (and (eqv? (peek-at 1) #\') (eqv? (peek-at 2) #\'))
           (fail "multi-line strings can't be keys"))
         (literal-string)]
        [(bare-key-char? (peek))
         (let loop ([acc '()])
           (if (bare-key-char? (peek))
               (loop (cons (next!) acc))
               (list->string (reverse acc))))]
        [else (fail "expected a key")]))

    ;; a.b."c d" => ("a" "b" "c d")
    (define (dotted-key)
      (let loop ([keys (list (simple-key))])
        (skip-ws!)
        (if (at? #\.)
            (begin (next!) (skip-ws!) (loop (cons (simple-key) keys)))
            (reverse keys))))

    (define (key->string keys)
      (fold-left (lambda (acc k) (if (string=? acc "") k (string-append acc "." k))) "" keys))

    ;; ---- strings

    (define (hex-digits n)
      (let loop ([i 0] [value 0])
        (if (= i n)
            value
            (let ([c (peek)])
              (unless (and (char? c) (char->hex c)) (fail "expected ~a hex digits" n))
              (next!)
              (loop (+ i 1) (+ (* value 16) (char->hex c)))))))

    (define (char->hex c)
      (cond
        [(char<=? #\0 c #\9) (- (char->integer c) 48)]
        [(char<=? #\a c #\f) (- (char->integer c) 87)]
        [(char<=? #\A c #\F) (- (char->integer c) 55)]
        [else #f]))

    ;; After a backslash in a basic string.
    (define (escape! out)
      (let ([c (peek)])
        (case c
          [(#\b) (next!) (put-char out #\backspace)]
          [(#\t) (next!) (put-char out #\tab)]
          [(#\n) (next!) (put-char out #\newline)]
          [(#\f) (next!) (put-char out #\page)]
          [(#\r) (next!) (put-char out #\return)]
          [(#\" #\\) (next!) (put-char out c)]
          [(#\u #\U)
           (next!)
           (let ([n (hex-digits (if (char=? c #\u) 4 8))])
             (unless (or (< n #xD800) (< #xDFFF n #x110000))
               (fail "\\~a~x is not a Unicode scalar value" c n))
             (put-char out (integer->char n)))]
          [else (fail "invalid escape \\~a" (if (char? c) c "<end of input>"))])))

    ;; Calls READER with a procedure that reports the string as unterminated,
    ;; at the position of its opening quote.
    (define (from-opening-quote what reader)
      (let ([line (source-line s)] [col (source-column s)])
        (reader (lambda () (raise-parse-error 'toml line col "unterminated ~a" what)))))

    (define (string-char! out c)
      (when (control? c) (fail "control character U+~4,'0x in string" (char->integer c)))
      (put-char out (next!)))

    (define (basic-string)
      (from-opening-quote "string" (lambda (unterminated) (basic-string* unterminated))))
    (define (basic-string* unterminated)
      (next!)
      (let-values ([(out get) (open-string-output-port)])
        (let loop ()
          (let ([c (peek)])
            (cond
              [(eof-object? c) (unterminated)]
              [(char=? c #\") (next!) (get)]
              [(char=? c #\\) (next!) (escape! out) (loop)]
              [(or (char=? c #\newline) (char=? c #\return)) (fail "newline in a single-line string")]
              [else (string-char! out c) (loop)])))))

    (define (literal-string)
      (from-opening-quote "string" (lambda (unterminated) (literal-string* unterminated))))
    (define (literal-string* unterminated)
      (next!)
      (let-values ([(out get) (open-string-output-port)])
        (let loop ()
          (let ([c (peek)])
            (cond
              [(eof-object? c) (unterminated)]
              [(char=? c #\') (next!) (get)]
              [(or (char=? c #\newline) (char=? c #\return)) (fail "newline in a single-line string")]
              [else (string-char! out c) (loop)])))))

    ;; """...""" and '''...''' (QUOTE is the delimiter character). A newline
    ;; right after the opening delimiter is dropped; CRLF becomes LF; up to two
    ;; quotes may sit just before the closing delimiter.
    (define (multiline-string quote escapes?)
      (from-opening-quote "multi-line string"
        (lambda (unterminated) (multiline-string* quote escapes? unterminated))))
    (define (multiline-string* quote escapes? unterminated)
      (next!) (next!) (next!)
      (when (newline-ahead?) (newline!))
      (let-values ([(out get) (open-string-output-port)])
        (let loop ()
          (let ([c (peek)])
            (cond
              [(eof-object? c) (unterminated)]
              [(char=? c quote)
               (let count ([n 0])
                 (if (and (< n 6) (eqv? (peek-at n) quote)) ; chez-formats-bhx.3: stop at 6, already an error
                     (count (+ n 1))
                     (cond
                       [(< n 3) (do ([i 0 (+ i 1)]) ((= i n)) (put-char out (next!))) (loop)]
                       [(> n 5) (fail "too many quotes at the end of a multi-line string")]
                       [else
                        (do ([i 0 (+ i 1)]) ((= i (- n 3))) (put-char out (next!)))
                        (next!) (next!) (next!)
                        (get)])))]
              [(newline-ahead?) (newline!) (put-char out #\newline) (loop)]
              [(and escapes? (char=? c #\\))
               (next!)
               (if (or (ws? (peek)) (newline-ahead?))
                   ;; line-ending backslash: drop whitespace up to the next
                   ;; non-whitespace character, newlines included
                   (begin
                     (skip-ws!)
                     (unless (newline-ahead?) (fail "invalid escape: \\ followed by a space"))
                     (let trim ()
                       (skip-ws!)
                       (when (newline-ahead?) (newline!) (trim))))
                   (escape! out))
               (loop)]
              [else (string-char! out c) (loop)])))))

    ;; ---- numbers and dates

    ;; The characters a number, date or time can contain.
    (define (token-char? c)
      (and (char? c)
           (or (bare-key-char? c) (memv c '(#\+ #\. #\:)))))

    (define (read-token)
      (let loop ([acc '()])
        (if (token-char? (peek))
            (loop (cons (next!) acc))
            (list->string (reverse acc)))))

    (define (digit? c) (and (char? c) (char<=? #\0 c #\9)))

    ;; "1979-05-27" followed by " 07:..." is one date-time.
    (define (number-or-date)
      (let* ([line (source-line s)] [col (source-column s)]
             [token (read-token)]
             [token (if (and (date-shape? token) (at? #\space) (digit? (peek-at 1))
                             (digit? (peek-at 2)) (eqv? (peek-at 3) #\:))
                        (begin (next!) (string-append token "T" (read-token)))
                        token)])
        (define (bad what) (raise-parse-error 'toml line col "invalid ~a ~a" what (abbreviate token)))
        (cond
          [(string=? token "") (fail "expected a value")]
          ;; chez-formats-bhx.3: string->number is superlinear in the digit count
          [(> (string-length token) 4096)
           (raise-parse-error 'toml line col "number is longer than 4096 characters")]
          [(or (date-shape? token) (time-shape? token)) (or (parse-datetime token) (bad "date or time"))]
          [else (or (parse-number token) (bad "number"))])))

    (define (date-shape? t)
      (and (>= (string-length t) 10)
           (for-all (lambda (i) (digit? (string-ref t i))) '(0 1 2 3 5 6 8 9))
           (char=? (string-ref t 4) #\-) (char=? (string-ref t 7) #\-)))

    (define (time-shape? t)
      (and (>= (string-length t) 3) (digit? (string-ref t 0)) (digit? (string-ref t 1))
           (char=? (string-ref t 2) #\:)))

    ;; Validates the rules for digits and underscores, then reads the number.
    ;; Returns #f when the token isn't a valid TOML number.
    (define (parse-number t)
      (let* ([n (string-length t)]
             [sign (and (> n 0) (memv (string-ref t 0) '(#\+ #\-)) (string-ref t 0))]
             [body (if sign (substring t 1 n) t)])
        (define (signed x) (if (eqv? sign #\-) (- x) x))
        (cond
          [(string=? body "inf") (if (eqv? sign #\-) -inf.0 +inf.0)]
          [(string=? body "nan") +nan.0]
          [(and (> (string-length body) 2) (char=? (string-ref body 0) #\0)
                (memv (string-ref body 1) '(#\x #\o #\b)))
           (and (not sign)
                (let ([radix (case (string-ref body 1) [(#\x) 16] [(#\o) 8] [else 2])]
                      [digits (substring body 2 (string-length body))])
                  (and (digits-ok? digits (lambda (c) (radix-digit? c radix)))
                       (in-range (string->number (strip-underscores digits) radix)))))]
          [else (decimal body signed)])))

    (define (radix-digit? c radix)
      (let ([v (char->hex c)]) (and v (< v radix))))

    ;; DIGITS is non-empty, made of digits and single underscores between them.
    (define (digits-ok? digits digit?)
      (let ([n (string-length digits)])
        (and (> n 0)
             (digit? (string-ref digits 0))
             (digit? (string-ref digits (- n 1)))
             (let loop ([i 0])
               (or (= i n)
                   (let ([c (string-ref digits i)])
                     (cond
                       [(digit? c) (loop (+ i 1))]
                       [(char=? c #\_) (and (digit? (string-ref digits (+ i 1))) (loop (+ i 1)))]
                       [else #f])))))))

    (define (strip-underscores t)
      (list->string (remv #\_ (string->list t))))

    (define (in-range x)
      (and (<= (- (expt 2 63)) x (- (expt 2 63) 1)) x))

    ;; int [. frac] [e exp], with no leading zeros in the integer part.
    (define (decimal body signed)
      (let* ([n (string-length body)]
             [e (let loop ([i 0]) (cond [(= i n) #f] [(memv (string-ref body i) '(#\e #\E)) i] [else (loop (+ i 1))]))]
             [mantissa (if e (substring body 0 e) body)]
             [exponent (and e (substring body (+ e 1) n))]
             [dot (let loop ([i 0]) (cond [(= i (string-length mantissa)) #f]
                                          [(char=? (string-ref mantissa i) #\.) i]
                                          [else (loop (+ i 1))]))]
             [int (if dot (substring mantissa 0 dot) mantissa)]
             [frac (and dot (substring mantissa (+ dot 1) (string-length mantissa)))])
        (and (digits-ok? int digit?)
             (or (= (string-length int) 1) (not (char=? (string-ref int 0) #\0)))
             (or (not frac) (digits-ok? frac digit?))
             (or (not exponent)
                 (let ([x (if (and (> (string-length exponent) 0)
                                   (memv (string-ref exponent 0) '(#\+ #\-)))
                              (substring exponent 1 (string-length exponent))
                              exponent)])
                   (digits-ok? x digit?)))
             (if (or frac exponent)
                 (let ([x (string->number
                            (string-append (strip-underscores mantissa)
                                           (if exponent (string-append "e" (strip-underscores exponent)) "")))])
                   (and x (signed (inexact x))))
                 (in-range (signed (string->number (strip-underscores int))))))))

    ;; Dates and times, by RFC 3339 with TOML's relaxations (T, t or space;
    ;; Z or z; seconds required). Returns #f when malformed.
    (define (parse-datetime t)
      (let ([n (string-length t)] [i 0])
        (define (num width)
          (and (<= (+ i width) n)
               (let loop ([k 0] [v 0])
                 (if (= k width)
                     (begin (set! i (+ i width)) v)
                     (let ([c (string-ref t (+ i k))])
                       (and (digit? c) (loop (+ k 1) (+ (* v 10) (- (char->integer c) 48)))))))))
        (define (lit c) (and (< i n) (char=? (string-ref t i) c) (begin (set! i (+ i 1)) #t)))
        (define (date)
          (let* ([y (num 4)] [_ (and y (lit #\-))] [m (and _ (num 2))]
                 [_ (and m (lit #\-))] [d (and _ (num 2))])
            (and d (<= 1 m 12) (<= 1 d (days-in-month y m)) (make-local-date y m d))))
        (define (time)
          (let* ([h (num 2)] [_ (and h (lit #\:))] [mi (and _ (num 2))]
                 [_ (and mi (lit #\:))] [sec (and _ (num 2))])
            (and sec (<= h 23) (<= mi 59) (<= sec 60)
                 (let ([ns (if (lit #\.)
                               (let loop ([k 0] [v 0])
                                 (if (and (< i n) (digit? (string-ref t i)))
                                     (let ([c (string-ref t i)])
                                       (set! i (+ i 1))
                                       ;; digits past nanoseconds are truncated
                                       (loop (+ k 1) (if (< k 9) (+ (* v 10) (- (char->integer c) 48)) v)))
                                     (and (> k 0) (* v (expt 10 (max 0 (- 9 k)))))))
                               0)])
                   (and ns (make-local-time h mi sec ns))))))
        (define (offset)
          (cond
            [(or (lit #\Z) (lit #\z)) 0]
            [(and (< i n) (memv (string-ref t i) '(#\+ #\-)))
             (let* ([sign (if (char=? (string-ref t i) #\-) -1 1)]
                    [_ (set! i (+ i 1))]
                    [h (num 2)] [_ (and h (lit #\:))] [m (and _ (num 2))])
               (and m (<= h 23) (<= m 59) (* sign (+ (* h 60) m))))]
            [else 'none]))
        (let ([v (if (time-shape? t)
                     (time)
                     (let ([d (date)])
                       (and d
                            (if (= i n)
                                d
                                (and (or (lit #\T) (lit #\t))
                                     (let ([tm (time)])
                                       (and tm
                                            (let ([o (offset)])
                                              (cond
                                                [(not o) #f]
                                                [(eq? o 'none) (make-local-datetime d tm)]
                                                [else (make-offset-datetime d tm o)])))))))))])
          (and v (= i n) v))))

    (define (days-in-month y m)
      (case m
        [(2) (if (and (zero? (mod y 4)) (or (not (zero? (mod y 100))) (zero? (mod y 400)))) 29 28)]
        [(4 6 9 11) 30]
        [else 31]))

    ;; ---- values

    (define (keyword word value)
      (let loop ([i 0])
        (cond
          [(= i (string-length word))
           (when (token-char? (peek)) (fail "invalid value"))
           value]
          [(eqv? (peek) (string-ref word i)) (next!) (loop (+ i 1))]
          [else (fail "invalid value")])))

    (define (value)
      (let ([c (peek)])
        (cond
          [(eof-object? c) (fail "expected a value")]
          [(char=? c #\")
           (if (and (eqv? (peek-at 1) #\") (eqv? (peek-at 2) #\"))
               (multiline-string #\" #t)
               (basic-string))]
          [(char=? c #\')
           (if (and (eqv? (peek-at 1) #\') (eqv? (peek-at 2) #\'))
               (multiline-string #\' #f)
               (literal-string))]
          [(char=? c #\t) (keyword "true" #t)]
          [(char=? c #\f) (keyword "false" #f)]
          [(char=? c #\[) (array)]
          [(char=? c #\{) (inline-table)]
          [(token-char? c) (number-or-date)]
          [else (fail "expected a value, found ~s" c)])))

    (define (array)
      (next!)
      (let loop ([items '()])
        (skip-ws-newlines-comments!)
        (if (at? #\])
            (begin (next!) (list->vector (reverse items)))
            (let ([items (cons (value) items)])
              (skip-ws-newlines-comments!)
              (cond
                [(at? #\,) (next!) (loop items)]
                [(at? #\]) (next!) (list->vector (reverse items))]
                [else (fail "expected , or ] in array")])))))

    (define (inline-table)
      (next!)
      (let ([t (make-tbl 'inline)])
        (skip-ws!)
        (if (at? #\})
            (next!)
            (let loop ()
              (key-value! t)
              (skip-ws!)
              (cond
                [(at? #\,) (next!) (skip-ws!)
                 (when (at? #\}) (fail "trailing comma in inline table"))
                 (loop)]
                [(at? #\}) (next!)]
                [else (fail "expected , or } in inline table")])))
        ;; closed: from here on it is plain data and can't be extended
        (finish t)))

    ;; ---- definitions

    ;; key = value, in table T. Dotted keys create (or extend) tables of kind
    ;; dotted; nothing else may be extended this way.
    (define (key-value! t)
      (let* ([line (source-line s)] [col (source-column s)] [keys (dotted-key)])
        (define (fail-key message . args)
          (apply raise-parse-error 'toml line col message args))
        (skip-ws!)
        (expect! #\= "= after the key")
        (skip-ws!)
        (let ([v (value)])
          (let walk ([t t] [keys keys] [path '()])
            (let* ([key (car keys)] [existing (tbl-ref t key)] [path (append path (list key))])
              (cond
                [(null? (cdr keys))
                 (unless (absent? existing) (fail-key "~a is already defined" (key->string path)))
                 (tbl-set! t key v)]
                [(absent? existing)
                 (let ([sub (make-tbl 'dotted)]) (tbl-set! t key sub) (walk sub (cdr keys) path))]
                [(and (tbl? existing) (eq? (tbl-kind existing) 'dotted))
                 (walk existing (cdr keys) path)]
                [else (fail-key "~a is already defined" (key->string path))]))))))

    ;; [a.b] (array? #f) or [[a.b]] (array? #t). Makes the target current.
    (define (header! array?)
      (let ([line (source-line s)] [col (source-column s)])
        (define (fail-header message . args)
          (apply raise-parse-error 'toml line col message args))
        (next!)
        (when array? (next!))
        (skip-ws!)
        (let ([keys (dotted-key)])
          (expect! #\] "]")
          (when array?
            (unless (at? #\]) (fail "expected ]] to close the header"))
            (next!))
          (let walk ([t root] [keys keys] [path '()])
            (let* ([key (car keys)] [existing (tbl-ref t key)] [path (append path (list key))]
                   [name (key->string path)])
              (cond
                [(pair? (cdr keys))
                 ;; a parent: create it, or step into it
                 (cond
                   [(absent? existing)
                    (let ([sub (make-tbl 'implicit)]) (tbl-set! t key sub) (walk sub (cdr keys) path))]
                   [(and (tbl? existing) (not (eq? (tbl-kind existing) 'inline)))
                    (walk existing (cdr keys) path)]
                   [(aot? existing) (walk (car (aot-tables existing)) (cdr keys) path)]
                   [else (fail-header "~a is not a table" name)])]
                [array?
                 (let ([new (make-tbl 'header)])
                   (cond
                     [(absent? existing) (tbl-set! t key (make-aot (list new)))]
                     [(aot? existing) (aot-tables-set! existing (cons new (aot-tables existing)))]
                     [else (fail-header "~a is already defined and is not an array of tables" name)])
                   (set! current new))]
                [(absent? existing)
                 (let ([new (make-tbl 'header)]) (tbl-set! t key new) (set! current new))]
                [(and (tbl? existing) (eq? (tbl-kind existing) 'implicit))
                 (tbl-kind-set! existing 'header)
                 (set! current existing)]
                [else (fail-header "table ~a is already defined" name)]))))))

    (source-skip-bom! s)
    (let loop ()
      (skip-ws!)
      (let ([c (peek)])
        (cond
          [(eof-object? c) root]
          [(newline-ahead?) (newline!) (loop)]
          [(char=? c #\#) (skip-comment!) (end-of-line!) (loop)]
          [(char=? c #\[) (header! (eqv? (peek-at 1) #\[)) (end-of-line!) (loop)]
          [else (key-value! current) (end-of-line!) (loop)]))))

  ;; -------------------------------------------------------------- serializer

  ;; Within each table, entries keep their order. Tables and arrays of tables
  ;; that come after the last plain value are written as [headers]; any that
  ;; come before a plain value are written inline, so that reading the output
  ;; gives back the same order.

  (define (table? v) (and (list? v) (for-all (lambda (e) (and (pair? e) (string? (car e)))) v)))
  (define (table-array? v)
    (and (vector? v) (> (vector-length v) 0) (for-all table? (vector->list v))))
  (define (section? v) (or (table? v) (table-array? v)))

  (define (toml-serialize-string doc)
    (unless (table? doc)
      (raise-serialize-error 'toml "a document must be a table (an alist with string keys), got ~s" doc))
    (let ([text (call-with-string-output-port (lambda (port) (write-table doc '() port)))])
      ;; every header is written after a blank line; drop the one at the very top
      (if (and (> (string-length text) 0) (char=? (string-ref text 0) #\newline))
          (substring text 1 (string-length text))
          text)))

  (define (toml-serialize-port doc port)
    (put-string port (toml-serialize-string doc)))

  ;; Writes the entries of TABLE, whose header (if any) has been written.
  (define (write-table table path port)
    (let* ([split (let loop ([rest (reverse table)] [tail '()])
                    (if (and (pair? rest) (section? (cdar rest)))
                        (loop (cdr rest) (cons (car rest) tail))
                        (cons (reverse rest) tail)))]
           [plain (car split)]
           [sections (cdr split)])
      (for-each
        (lambda (e)
          (put-string port (key->toml (car e)))
          (put-string port " = ")
          (write-value (cdr e) port)
          (newline port))
        plain)
      (for-each
        (lambda (e)
          (let ([path (append path (list (car e)))] [v (cdr e)])
            (if (table? v)
                (begin
                  (fprintf port "\n[~a]~%" (path->toml path))
                  (write-table v path port))
                (vector-for-each
                  (lambda (t)
                    (fprintf port "\n[[~a]]~%" (path->toml path))
                    (write-table t path port))
                  v))))
        sections)))

  (define (path->toml path)
    (fold-left (lambda (acc k) (if (string=? acc "") (key->toml k) (string-append acc "." (key->toml k))))
               "" path))

  (define (key->toml k)
    (if (and (> (string-length k) 0)
             (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)
                                      (char=? c #\_) (char=? c #\-)))
                      (string->list k)))
        k
        (string->toml k)))

  (define (string->toml str)
    (call-with-string-output-port
      (lambda (p)
        (put-char p #\")
        (string-for-each
          (lambda (c)
            (case c
              [(#\") (put-string p "\\\"")]
              [(#\\) (put-string p "\\\\")]
              [(#\backspace) (put-string p "\\b")]
              [(#\tab) (put-string p "\\t")]
              [(#\newline) (put-string p "\\n")]
              [(#\page) (put-string p "\\f")]
              [(#\return) (put-string p "\\r")]
              [else
               (let ([n (char->integer c)])
                 (if (or (< n 32) (= n 127))
                     (fprintf p "\\u~4,'0x" n)
                     (put-char p c)))]))
          str)
        (put-char p #\"))))

  (define (write-value v port)
    (cond
      [(string? v) (put-string port (string->toml v))]
      [(boolean? v) (put-string port (if v "true" "false"))]
      [(and (integer? v) (exact? v))
       (unless (<= (- (expt 2 63)) v (- (expt 2 63) 1))
         (raise-serialize-error 'toml "integer ~a is outside the 64-bit range" v))
       (put-string port (number->string v))]
      [(flonum? v) (put-string port (float->toml v))]
      [(datetime? v) (put-string port (datetime->string v))]
      [(vector? v)
       (put-char port #\[)
       (let ([n (vector-length v)])
         (do ([i 0 (+ i 1)]) ((= i n))
           (unless (= i 0) (put-string port ", "))
           (write-value (vector-ref v i) port)))
       (put-char port #\])]
      [(table? v)
       (put-char port #\{)
       (let loop ([es v] [first? #t])
         (unless (null? es)
           (put-string port (if first? " " ", "))
           (put-string port (key->toml (caar es)))
           (put-string port " = ")
           (write-value (cdar es) port)
           (loop (cdr es) #f)))
       (put-string port (if (null? v) "}" " }"))]
      [(null-value? v) (raise-serialize-error 'toml "TOML has no null")]
      [else (raise-serialize-error 'toml "can't write ~s as TOML" v)]))

  (define (float->toml x)
    (cond
      [(nan? x) "nan"]
      [(infinite? x) (if (positive? x) "inf" "-inf")]
      ;; chez-formats-bhx.3
      [else (flonum->decimal x)])))
