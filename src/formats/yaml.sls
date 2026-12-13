;; chez-formats-sed.5
;; (formats yaml): a documented subset of YAML 1.2.
;;
;; Supported: block mappings and sequences (including compact forms such as
;; "- key: value" and sequences at the same indentation as their key), flow
;; collections, plain / single-quoted / double-quoted scalars, literal (|) and
;; folded (>) block scalars with chomping and indentation indicators,
;; comments, anchors and aliases, merge keys (<<, an extension from YAML 1.1),
;; the core-schema tags (!!str !!int !!float !!bool !!null !!map !!seq),
;; %YAML directives and multi-document streams.
;;
;; Rejected with an error naming the feature: explicit keys (? key),
;; collections or aliases as keys, empty keys, other tags (!foo, !!binary,
;; !!set, !!timestamp ...) and %TAG directives.
;;
;; Data model: mappings are alists with string keys (a key is its source
;; text: "1: a" gives ("1" . "a")); sequences are vectors; plain scalars are
;; resolved by the YAML 1.2 core schema (null, booleans, integers, floats,
;; else strings); quoted and block scalars are strings. Duplicate keys are an
;; error.
;;
;; Safety: no tag ever runs code; 'max-size bounds the input, 'max-depth the
;; nesting (counted through aliases) and 'max-nodes the node count of the
;; document as aliases expand it, which stops "billion laughs" inputs.
;;
;; The parser reads the whole input into a string (bounded by 'max-size) and
;; walks it with an index: YAML's indentation rules need lookahead across lines.
(library (formats yaml)
  (export yaml-parse-string yaml-parse-port yaml-parse-file
          yaml-serialize-string yaml-serialize-port)
  (import (chezscheme) (formats common))

  (define parse-defaults
    '((all-documents . #f)       ; return a vector of every document
      (max-size . 16777216)      ; characters of input
      (max-depth . 512)          ; nesting of collections
      (max-nodes . 1000000)))    ; nodes, with aliases expanded

  ;; ------------------------------------------------------------ entry points

  (define (yaml-parse-string text . options)
    (let ([o (parse-options 'yaml-parse-string options parse-defaults)])
      (when (> (string-length text) (option-ref o 'max-size))
        (size-error text (option-ref o 'max-size)))
      (parse-text text o)))

  (define (yaml-parse-port port . options)
    (let ([o (parse-options 'yaml-parse-port options parse-defaults)])
      (parse-text (read-limited port (option-ref o 'max-size)) o)))

  (define (yaml-parse-file path . options)
    (call-with-input-file/utf8 path (lambda (port) (apply yaml-parse-port port options))))

  ;; 1-based line and column of index I in TEXT.
  (define (line+col text i)
    (let loop ([j 0] [line 1] [start 0])
      (cond
        [(= j i) (values line (+ 1 (- i start)))]
        [(char=? (string-ref text j) #\newline) (loop (+ j 1) (+ line 1) (+ j 1))]
        [else (loop (+ j 1) line start)])))

  (define (size-error text max)
    (let-values ([(line col) (line+col text (min max (string-length text)))])
      (raise-parse-error 'yaml line col "document is larger than the 'max-size limit (~a characters)" max)))

  ;; Reads all of PORT, but no more than MAX characters. get-string-some
  ;; returns the characters decoded before an invalid byte, so the error
  ;; position is exact.
  (define (read-limited port max)
    (let-values ([(out get) (open-string-output-port)])
      (let loop ([total 0])
        (let ([chunk (guard (c [(i/o-decoding-error? c)
                                (let ([text (get)])
                                  (let-values ([(line col) (line+col text (string-length text))])
                                    (raise-parse-error 'yaml line col "invalid UTF-8")))])
                       (get-string-some port))])
          (if (eof-object? chunk)
              (get)
              (let ([total (+ total (string-length chunk))])
                (put-string out chunk)
                (when (> total max) (size-error (get) max))
                (loop total)))))))

  ;; CRLF and lone CR become LF (columns don't change); a leading BOM goes.
  (define (normalize text)
    (let ([n (string-length text)])
      (let-values ([(out get) (open-string-output-port)])
        (let loop ([i (if (and (> n 0) (char=? (string-ref text 0) #\xFEFF)) 1 0)])
          (cond
            [(= i n) (get)]
            [(char=? (string-ref text i) #\return)
             (put-char out #\newline)
             (loop (if (and (< (+ i 1) n) (char=? (string-ref text (+ i 1)) #\newline)) (+ i 2) (+ i 1)))]
            [else (put-char out (string-ref text i)) (loop (+ i 1))])))))

  (define (parse-text raw o)
    (let* ([text (normalize raw)]
           [docs (parse-stream text o)])
      (if (option-ref o 'all-documents)
          (list->vector (map car docs))
          (case (length docs)
            [(0) null]
            [(1) (caar docs)]
            [else
             (let-values ([(line col) (line+col text (cdadr docs))])
               (raise-parse-error 'yaml line col
                 "the input has ~a documents; pass 'all-documents #t to read them all"
                 (length docs)))]))))

  ;; ------------------------------------------------------------ core schema

  (define (digits? s from to ok?)
    (and (< from to)
         (let loop ([i from])
           (or (= i to) (and (ok? (string-ref s i)) (loop (+ i 1)))))))
  (define (dec? c) (char<=? #\0 c #\9))
  (define (oct? c) (char<=? #\0 c #\7))
  (define (hex? c) (or (dec? c) (char<=? #\a (char-downcase c) #\f)))

  ;; [-+]? ( \. [0-9]+ | [0-9]+ ( \. [0-9]* )? ) ( [eE] [-+]? [0-9]+ )?
  (define (float-form? s)
    (let* ([n (string-length s)]
           [i (if (and (> n 0) (memv (string-ref s 0) '(#\+ #\-))) 1 0)])
      (define (run i) (let loop ([j i]) (if (and (< j n) (dec? (string-ref s j))) (loop (+ j 1)) j)))
      (let* ([a (run i)]                                     ; integer digits [i, a)
             [dot (and (< a n) (char=? (string-ref s a) #\.))]
             [b (if dot (run (+ a 1)) a)]                    ; fraction digits [a+1, b)
             [mantissa-ok (if dot (or (> a i) (> b (+ a 1))) (> a i))])
        (and mantissa-ok
             (or (= b n)
                 (and (memv (string-ref s b) '(#\e #\E))
                      (let* ([k (+ b 1)]
                             [k (if (and (< k n) (memv (string-ref s k) '(#\+ #\-))) (+ k 1) k)])
                        (and (< k n) (= (run k) n)))))))))

  ;; chez-formats-bhx.3: number text longer than this is an error. Chez's
  ;; string->number is superlinear in the digit count (200k digits take 2 s).
  (define max-number-length 4096)
  (define number-too-long (list 'number-too-long))

  ;; Resolves a plain scalar. Returns the value (a string if nothing matches),
  ;; or number-too-long.
  (define (resolve s)
    (let ([n (string-length s)])
      (define-syntax number
        (syntax-rules () [(_ e) (if (> n max-number-length) number-too-long e)])) ; chez-formats-bhx.3
      (cond
        [(member s '("" "~" "null" "Null" "NULL")) null]
        [(member s '("true" "True" "TRUE")) #t]
        [(member s '("false" "False" "FALSE")) #f]
        [(and (> n 2) (string=? (substring s 0 2) "0o") (digits? s 2 n oct?))
         (number (string->number (substring s 2 n) 8))]
        [(and (> n 2) (string=? (substring s 0 2) "0x") (digits? s 2 n hex?))
         (number (string->number (substring s 2 n) 16))]
        [(let ([i (if (and (> n 0) (memv (string-ref s 0) '(#\+ #\-))) 1 0)])
           (digits? s i n dec?))
         (number (string->number (if (char=? (string-ref s 0) #\+) (substring s 1 n) s) 10))]
        [(member s '(".inf" ".Inf" ".INF" "+.inf" "+.Inf" "+.INF")) +inf.0]
        [(member s '("-.inf" "-.Inf" "-.INF")) -inf.0]
        [(member s '(".nan" ".NaN" ".NAN")) +nan.0]
        [(float-form? s)
         (number
           (let* ([t (if (char=? (string-ref s 0) #\+) (substring s 1 n) s)]
                  ;; "1." and ".5" need a digit on both sides for string->number
                  [t (if (char=? (string-ref t (- (string-length t) 1)) #\.) (string-append t "0") t)]
                  [x (string->number t 10)])
             (inexact x)))]
        [else s])))

  ;; ------------------------------------------------------------------ parser

  (define (parse-stream text o)
    (define n (string-length text))
    (define pos 0)
    (define anchors (make-hashtable string-hash string=?))
    (define max-depth (option-ref o 'max-depth))
    (define max-nodes (option-ref o 'max-nodes))
    (define depth 0)
    (define nodes 0)

    ;; ---- characters and positions

    (define (ch i) (and (< i n) (string-ref text i)))
    (define (cur) (ch pos))
    (define (at? c) (eqv? (cur) c))
    (define (space? c) (and c (or (char=? c #\space) (char=? c #\tab))))
    (define (blank-or-end? c) (or (not c) (space? c) (char=? c #\newline)))
    (define (flow-indicator? c) (and c (memv c '(#\, #\[ #\] #\{ #\})) #t))
    (define (line-end? c) (or (not c) (char=? c #\newline)))

    (define (fail-at i message . args)
      (let-values ([(line col) (line+col text (min i n))])
        (apply raise-parse-error 'yaml line col message args)))
    (define (fail message . args) (apply fail-at pos message args))
    (define (unsupported-at i feature)
      (fail-at i "unsupported YAML feature: ~a" feature))

    ;; 0-based column of index I.
    (define (col-of i)
      (let loop ([j i])
        (if (or (= j 0) (char=? (string-ref text (- j 1)) #\newline)) (- i j) (loop (- j 1)))))

    ;; Indentation of the line holding I: its leading spaces. (Tabs may
    ;; separate tokens but never indent.)
    (define (line-indent i)
      (let ([start (- i (col-of i))])
        (let loop ([j start]) (if (eqv? (ch j) #\space) (loop (+ j 1)) (- j start)))))

    ;; Block indentation is spaces only.
    (define (check-indent!)
      (let loop ([j (- pos 1)])
        (when (and (>= j 0) (not (char=? (string-ref text j) #\newline)))
          (when (char=? (string-ref text j) #\tab)
            (fail-at j "tabs can't be used for indentation"))
          (loop (- j 1)))))

    (define (skip-spaces!) (when (space? (cur)) (set! pos (+ pos 1)) (skip-spaces!)))

    (define (skip-comment!)
      (when (at? #\#)
        (let loop () (unless (line-end? (cur)) (set! pos (+ pos 1)) (loop)))))

    (define (rest-of-line-empty?) (or (line-end? (cur)) (at? #\#)))

    ;; Skips spaces, comments and line breaks up to the next content.
    (define (skip-to-next-content!)
      (when (and (at? #\#) (> pos 0) (not (blank-or-end? (ch (- pos 1)))))
        (fail "a comment needs whitespace before it"))
      (let loop ()
        (skip-spaces!)
        (skip-comment!)
        (when (at? #\newline) (set! pos (+ pos 1)) (loop))))

    ;; "---" or "..." at the start of a line, followed by whitespace or the end.
    (define (marker-at? i s)
      (and (or (= i 0) (char=? (string-ref text (- i 1)) #\newline))
           (<= (+ i 3) n)
           (string=? (substring text i (+ i 3)) s)
           (blank-or-end? (ch (+ i 3)))))
    (define (doc-marker-here?) (or (marker-at? pos "---") (marker-at? pos "...")))
    (define (seq-entry-here?) (and (at? #\-) (blank-or-end? (ch (+ pos 1)))))

    ;; ---- limits

    (define (enter!)
      (set! depth (+ depth 1))
      (when (> depth max-depth)
        (fail "nesting is deeper than the 'max-depth limit (~a)" max-depth)))
    (define (leave!) (set! depth (- depth 1)))
    (define (count! k at)
      (set! nodes (+ nodes k))
      (when (> nodes max-nodes)
        (fail-at at "document has more than the 'max-nodes limit (~a nodes, aliases expanded)" max-nodes)))

    ;; (size . depth) of a value, aliases expanded. Memoized on identity, so
    ;; shared (aliased) values are measured once.
    (define memo (make-eq-hashtable))
    (define (measure v)
      (if (or (vector? v) (pair? v))
          (or (hashtable-ref memo v #f)
              (let* ([children (if (vector? v) (vector->list v) (map cdr v))]
                     [ms (map measure children)]
                     [m (cons (fold-left + 1 (map car ms))
                              (+ 1 (fold-left max 0 (map cdr ms))))])
                (hashtable-set! memo v m)
                m))
          (if (null? v) '(1 . 1) '(1 . 0))))

    ;; ---- properties: anchors and tags

    (define (name-end i)
      (let loop ([j i])
        (let ([c (ch j)])
          (if (or (blank-or-end? c) (flow-indicator? c)) j (loop (+ j 1))))))

    ;; Returns (values anchor tag); each is #f when absent.
    (define (read-props)
      (let loop ([anchor #f] [tag #f])
        (cond
          [(and (at? #\&) (not anchor))
           (let ([end (name-end (+ pos 1))])
             (when (= end (+ pos 1)) (fail "expected an anchor name after &"))
             (let ([name (substring text (+ pos 1) end)])
               (set! pos end)
               (skip-spaces!)
               (loop name tag)))]
          [(and (at? #\!) (not tag))
           (let ([t (read-tag)]) (skip-spaces!) (loop anchor t))]
          [(or (at? #\&) (at? #\!)) (fail "a node can have only one anchor and one tag")]
          [else (values anchor tag)])))

    (define core-tags '("str" "int" "float" "bool" "null" "map" "seq"))

    ;; Returns one of the symbols str int float bool null map seq, or
    ;; nonspecific for a lone "!".
    (define (read-tag)
      (let* ([start pos]
             [end (if (eqv? (ch (+ pos 1)) #\<)
                      (let loop ([j (+ pos 2)])
                        (cond
                          [(not (ch j)) (fail "unterminated verbatim tag")]
                          [(char=? (ch j) #\>) (+ j 1)]
                          [else (loop (+ j 1))]))
                      (name-end pos))]
             [written (substring text start end)])
        (set! pos end)
        (cond
          [(string=? written "!") 'nonspecific]
          [(and (> (string-length written) 2) (string=? (substring written 0 2) "!!")
                (member (substring written 2 (string-length written)) core-tags))
           (string->symbol (substring written 2 (string-length written)))]
          [(let ([prefix "!<tag:yaml.org,2002:"])
             (and (> (string-length written) (+ (string-length prefix) 1))
                  (string=? (substring written 0 (string-length prefix)) prefix)
                  (let ([name (substring written (string-length prefix) (- (string-length written) 1))])
                    (and (member name core-tags) name))))
           => string->symbol]
          [else (unsupported-at start (format "tag ~a" written))])))

    ;; A scalar's value under TAG. RAW is its text; PLAIN? if unquoted.
    (define (scalar-value raw plain? tag at)
      ;; chez-formats-bhx.3
      (define (resolve* raw)
        (let ([v (resolve raw)])
          (when (eq? v number-too-long)
            (fail-at at "number is longer than ~a characters" max-number-length))
          v))
      (define (typed ok? what)
        (let ([v (resolve* raw)])
          (unless (ok? v) (fail-at at "~a is not a valid !!~a" (abbreviate raw) what))
          v))
      (case tag
        [(#f) (if plain? (resolve* raw) raw)]
        [(str nonspecific) raw]
        [(int) (typed (lambda (v) (and (integer? v) (exact? v))) "int")]
        [(float) (inexact (typed (lambda (v) (and (number? v) (real? v))) "float"))]
        [(bool) (typed boolean? "bool")]
        [(null) (typed null-value? "null")]
        [else (fail-at at "a scalar can't have the !!~a tag" tag)]))

    ;; The value of a node that has properties but no content.
    (define (empty-value tag at)
      (case tag
        [(#f null nonspecific) null]
        [(str) ""]
        [(map) '()]
        [(seq) '#()]
        [else (fail-at at "an empty node can't have the !!~a tag" tag)]))

    (define (check-collection-tag tag kind at)
      (unless (or (not tag) (eq? tag 'nonspecific) (eq? tag kind))
        (fail-at at "a ~a can't have the !!~a tag" (if (eq? kind 'map) "mapping" "sequence") tag)))

    (define (anchor! name value)
      (when name (hashtable-set! anchors name value))
      value)

    (define (alias!)
      (let* ([start pos] [end (name-end (+ pos 1))] [name (substring text (+ pos 1) end)])
        (when (string=? name "") (fail "expected an alias name after *"))
        (unless (hashtable-contains? anchors name) (fail "unknown alias *~a" name))
        (set! pos end)
        (let* ([v (hashtable-ref anchors name #f)] [m (measure v)])
          (when (> (+ depth (cdr m)) max-depth)
            (fail-at start "nesting is deeper than the 'max-depth limit (~a)" max-depth))
          (count! (car m) start)
          v)))

    ;; ---- scalars

    ;; Can a plain scalar start at I? FLOW? adds the flow-context rules.
    (define (plain-start? i flow?)
      (let ([c (ch i)])
        (cond
          [(or (blank-or-end? c)) #f]
          [(memv c '(#\- #\? #\:))
           (let ([d (ch (+ i 1))])
             (and (not (blank-or-end? d)) (not (and flow? (flow-indicator? d)))))]
          [(memv c '(#\, #\[ #\] #\{ #\} #\# #\& #\* #\! #\| #\> #\' #\" #\% #\@ #\`)) #f]
          [else #t])))

    ;; End (exclusive) of the plain text on the current line from I.
    (define (plain-segment-end i flow?)
      (let loop ([j i])
        (let ([c (ch j)])
          (cond
            [(line-end? c) j]
            [(and (char=? c #\:)
                  (let ([d (ch (+ j 1))]) (or (blank-or-end? d) (and flow? (flow-indicator? d)))))
             j]
            [(and (char=? c #\#) (> j i) (space? (ch (- j 1)))) j]
            [(and flow? (flow-indicator? c)) j]
            [else (loop (+ j 1))]))))

    (define (trim-end i from)
      (let loop ([j i]) (if (and (> j from) (space? (ch (- j 1)))) (loop (- j 1)) j)))

    ;; From the end of a line (I at a newline): the number of empty lines that
    ;; follow and the index of the next content line's first non-space, or
    ;; (values k #f) at the end of input.
    (define (scan-lines i)
      (let loop ([i i] [empty -1])
        (if (and (< i n) (char=? (string-ref text i) #\newline))
            (let skip ([j (+ i 1)])
              (cond
                [(space? (ch j)) (skip (+ j 1))]
                [(or (not (ch j)) (char=? (ch j) #\newline)) (loop j (+ empty 1))]
                [else (values (+ empty 1) j)]))
            (values (max empty 0) #f))))

    (define (fold-breaks out k)
      (if (= k 0) (put-char out #\space) (put-string out (make-string k #\newline))))

    ;; A plain scalar, possibly over several lines, in a node whose parent has
    ;; indentation PARENT. Leaves pos after its last non-space character.
    (define (read-plain parent flow?)
      (let-values ([(out get) (open-string-output-port)])
        (let loop ()
          (let* ([start pos] [end (plain-segment-end pos flow?)] [content-end (trim-end end start)])
            (put-string out text start (- content-end start))
            (set! pos content-end)
            ;; a continuation line?
            (let ([after (let skip ([j end]) (if (space? (ch j)) (skip (+ j 1)) j))])
              (when (eqv? (ch after) #\newline)
                (let-values ([(k next) (scan-lines after)])
                  (when (and next
                             (> (line-indent next) parent)
                             (not (char=? (string-ref text next) #\#))
                             (not (marker-at? (- next (col-of next)) "---"))
                             (not (marker-at? (- next (col-of next)) "..."))
                             (not (and flow? (flow-indicator? (ch next))))
                             (not (and flow? (char=? (ch next) #\:))))
                    (fold-breaks out k)
                    (set! pos next)
                    (loop)))))))
        (get)))

    ;; Folding inside quoted scalars: at a newline, drop trailing whitespace
    ;; (already held back by the caller), count empty lines, skip indentation.
    (define (quoted-break! out open parent)
      (let-values ([(k next) (scan-lines pos)])
        (unless next (fail-at open "unterminated quoted scalar"))
        (unless (> (line-indent next) parent)
          (fail-at next "continuation lines must be indented more than the enclosing block"))
        (when (or (marker-at? (- next (col-of next)) "---") (marker-at? (- next (col-of next)) "..."))
          (fail-at next "document marker inside a quoted scalar"))
        (set! pos next)
        k))

;; chez-formats-bhx.3: copies the pending whitespace run text[ws, pos)
    (define (flush-ws out ws) (put-string out text ws (- pos ws)))

    (define (read-single-quoted parent)
      (let ([open pos])
        (set! pos (+ pos 1))
        (let-values ([(out get) (open-string-output-port)])
          (let loop ([ws pos]) ; chez-formats-bhx.3: text[ws, pos) is whitespace not yet known to be inside a line
            (let ([c (cur)])
              (cond
                [(not c) (fail-at open "unterminated quoted scalar")]
                [(char=? c #\')
                 (if (eqv? (ch (+ pos 1)) #\')
                     (begin (flush-ws out ws) (put-char out #\') (set! pos (+ pos 2)) (loop pos))
                     (begin (flush-ws out ws) (set! pos (+ pos 1)) (get)))]
                [(space? c) (set! pos (+ pos 1)) (loop ws)]
                [(char=? c #\newline) (fold-breaks out (quoted-break! out open parent)) (loop pos)]
                [else (flush-ws out ws) (put-char out c) (set! pos (+ pos 1)) (loop pos)]))))))

    (define (read-double-quoted parent)
      (let ([open pos])
        (set! pos (+ pos 1))
        (let-values ([(out get) (open-string-output-port)])
          (define (hex k)
            (let ([s (and (<= (+ pos k) n) (substring text pos (+ pos k)))])
              (unless (and s (for-all hex? (string->list s))) (fail "expected ~a hex digits" k))
              (set! pos (+ pos k))
              (let ([v (string->number s 16)])
                (unless (or (< v #xD800) (< #xDFFF v #x110000)) (fail "invalid code point ~x" v))
                (integer->char v))))
          (let loop ([ws pos]) ; chez-formats-bhx.3
            (let ([c (cur)])
              (cond
                [(not c) (fail-at open "unterminated quoted scalar")]
                [(char=? c #\") (flush-ws out ws) (set! pos (+ pos 1)) (get)]
                [(space? c) (set! pos (+ pos 1)) (loop ws)]
                [(char=? c #\newline) (fold-breaks out (quoted-break! out open parent)) (loop pos)]
                [(char=? c #\\)
                 (flush-ws out ws)
                 (set! pos (+ pos 1))
                 (let ([e (cur)])
                   (set! pos (+ pos 1))
                   (case e
                     [(#\0) (put-char out #\nul)]
                     [(#\a) (put-char out #\alarm)]
                     [(#\b) (put-char out #\backspace)]
                     [(#\t #\tab) (put-char out #\tab)]
                     [(#\n) (put-char out #\newline)]
                     [(#\v) (put-char out #\vtab)]
                     [(#\f) (put-char out #\page)]
                     [(#\r) (put-char out #\return)]
                     [(#\e) (put-char out #\esc)]
                     [(#\space #\" #\/ #\\) (put-char out e)]
                     [(#\N) (put-char out #\x85)]
                     [(#\_) (put-char out #\xA0)]
                     [(#\L) (put-char out #\x2028)]
                     [(#\P) (put-char out #\x2029)]
                     [(#\x) (put-char out (hex 2))]
                     [(#\u) (put-char out (hex 4))]
                     [(#\U) (put-char out (hex 8))]
                     [(#\newline)
                      ;; escaped line break: no space; empty lines still count
                      (set! pos (- pos 1))
                      (let ([k (quoted-break! out open parent)])
                        (put-string out (make-string k #\newline)))]
                     [else (fail-at (- pos 2) "invalid escape \\~a" (or e ""))]))
                 (loop pos)]
                [else (flush-ws out ws) (put-char out c) (set! pos (+ pos 1)) (loop pos)]))))))

    ;; | or > with its header; PARENT is the enclosing indentation.
    (define (read-block-scalar parent)
      (let ([literal? (at? #\|)])
        (set! pos (+ pos 1))
        (let loop ([indent #f] [chomp 'clip])
          (let ([c (cur)])
            (cond
              [(and c (char<=? #\1 c #\9) (not indent))
               (set! pos (+ pos 1)) (loop (- (char->integer c) 48) chomp)]
              [(and (memv c '(#\+ #\-)) (eq? chomp 'clip))
               (set! pos (+ pos 1)) (loop indent (if (char=? c #\+) 'keep 'strip))]
              [else
               (skip-spaces!)
               (when (and (at? #\#) (not (space? (ch (- pos 1)))))
                 (fail "a comment needs whitespace before it"))
               (skip-comment!)
               (unless (line-end? (cur)) (fail "invalid block scalar header"))
               (block-scalar-body literal? chomp
                 (and indent (+ parent indent)) ; top level: parent -1, so |1 means column 0
                 parent)])))))

    ;; Reads the lines of a block scalar. INDENT is the content indentation,
    ;; or #f to detect it from the first non-empty line.
    (define (block-scalar-body literal? chomp indent parent)
      ;; pos is at the newline ending the header (or the end of input)
      (let collect ([i (if (< pos n) (+ pos 1) n)] [lines '()] [indent indent] [max-empty 0])
        ;; lines: newest first, each (text . more-indented?) or 'empty
        (define (line-indent i) (let loop ([j i]) (if (eqv? (ch j) #\space) (loop (+ j 1)) (- j i))))
        (define (finish end)
          (set! pos end)
          (build-block-scalar literal? chomp (reverse lines)))
        (if (>= i n)
            (finish n)
            (let* ([sp (line-indent i)]
                   [eol (let loop ([j i]) (if (or (= j n) (char=? (string-ref text j) #\newline)) j (loop (+ j 1))))]
                   [blank? (= (+ i sp) eol)] ; spaces only
                   [marker? (or (marker-at? i "---") (marker-at? i "..."))])
              ;; a whitespace-only line with a tab where indentation is expected
              (when (and (not marker?) (<= sp parent)
                         (let loop ([j (+ i sp)]) (and (< j eol) (or (char=? (string-ref text j) #\tab)
                                                                    (and (space? (ch j)) (loop (+ j 1)))))))
                (when (let loop ([j (+ i sp)]) (or (= j eol) (and (space? (ch j)) (loop (+ j 1)))))
                  (fail-at (+ i sp) "tabs can't be used for indentation")))
              (cond
                [marker? (finish i)]
                [(and blank? (or (not indent) (<= sp indent)))
                 ;; an empty line; spaces beyond the indentation would be content
                 (collect (min n (+ eol 1)) (cons 'empty lines) indent (max max-empty sp))]
                [else
                 (let ([indent (or indent sp)])
                   (cond
                     [(or (<= indent parent) (< sp indent))
                      ;; less indented: the scalar ended at the previous line
                      (finish i)]
                     [else
                      (when (and (not (null? lines)) (> max-empty indent)
                                 (for-all (lambda (l) (eq? l 'empty)) lines))
                        (fail-at i "a leading empty line has more spaces than the first content line"))
                      (let ([content (substring text (+ i indent) eol)])
                        (collect (min n (+ eol 1))
                                 (cons (cons content (and (> (string-length content) 0)
                                                          (space? (string-ref content 0))))
                                       lines)
                                 indent max-empty))]))])))))

    (define (build-block-scalar literal? chomp lines)
      ;; split off trailing empty lines
      (let* ([rev (reverse lines)]
             [trailing (let loop ([l rev] [k 0]) (if (and (pair? l) (eq? (car l) 'empty)) (loop (cdr l) (+ k 1)) k))]
             [body (reverse (list-tail rev trailing))])
        (let-values ([(out get) (open-string-output-port)])
          (let loop ([ls body] [prev #f] [empties 0])
            (cond
              [(null? ls) (void)]
              [(eq? (car ls) 'empty) (loop (cdr ls) prev (+ empties 1))]
              [else
               (let ([text (caar ls)] [more? (cdar ls)])
                 (cond
                   [(not prev) (put-string out (make-string empties #\newline))]
                   [literal? (put-string out (make-string (+ empties 1) #\newline))]
                   ;; folded: a single break between normal lines is a space
                   [(or more? (cdr prev)) (put-string out (make-string (+ empties 1) #\newline))]
                   [(= empties 0) (put-char out #\space)]
                   [else (put-string out (make-string empties #\newline))])
                 (put-string out text)
                 (loop (cdr ls) (car ls) 0))]))
          (let ([content (get)] [has-body? (exists pair? body)])
            (case chomp
              [(strip) content]
              [(clip) (if has-body? (string-append content "\n") "")]
              [else (string-append content
                                   (if has-body? "\n" "")
                                   (make-string trailing #\newline))])))))

    ;; ---- flow collections

    ;; Spaces, line breaks and comments inside a flow collection.
    ;; Lines inside a flow collection must be indented more than PARENT.
    (define (flow-skip! parent)
      (skip-spaces!)
      (cond
        [(at? #\#)
         (unless (blank-or-end? (ch (- pos 1))) (fail "a comment needs whitespace before it"))
         (skip-comment!) (flow-skip! parent)]
        [(at? #\newline)
         (set! pos (+ pos 1))
         (when (doc-marker-here?) (fail "document marker inside a flow collection"))
         (let ([sp (line-indent pos)])
           (skip-spaces!)
           (unless (or (line-end? (cur)) (at? #\#) (> sp parent))
             (fail "flow content must be indented more than the enclosing block")))
         (flow-skip! parent)]))

    ;; Reads a node in flow context. Returns (values value key) where KEY is
    ;; the scalar's text when the node could be a mapping key, else #f, and
    ;; json-like? is #t for quoted scalars and collections (after which ":"
    ;; needs no space).
    (define (flow-item parent)
      (let ([start pos])
        (let-values ([(anchor tag) (read-props)])
          (when (or anchor tag) (flow-skip! parent))
          (let ([c (cur)])
            (define (scalar raw plain?) (count! 1 start) (values (anchor! anchor (scalar-value raw plain? tag start)) raw #f))
            (cond
              [(eqv? c #\[) (check-collection-tag tag 'seq start) (values (anchor! anchor (flow-seq parent)) #f #t)]
              [(eqv? c #\{) (check-collection-tag tag 'map start) (values (anchor! anchor (flow-map parent)) #f #t)]
              [(eqv? c #\*)
               (when (or anchor tag) (fail-at start "an alias can't have an anchor or a tag"))
               (values (alias!) #f #f)]
              [(eqv? c #\") (let-values ([(v k j) (scalar (read-double-quoted parent) #f)]) (values v k #t))]
              [(eqv? c #\') (let-values ([(v k j) (scalar (read-single-quoted parent) #f)]) (values v k #t))]
              [(plain-start? pos #t) (scalar (read-plain parent #t) #t)]
              [(or (memv c '(#\, #\] #\})) (and (eqv? c #\:) (blank-or-end? (ch (+ pos 1)))))
               (if (or anchor tag)
                   (values (anchor! anchor (empty-value tag start)) "" #f)
                   (fail "expected a value"))]
              [(eqv? c #\?) (unsupported-at pos "explicit mapping keys (? key)")]
              [(not c) (fail "unterminated flow collection")]
              [else (fail "unexpected character ~s" c)])))))

    ;; Is ":" at pos a value indicator? After a JSON-like node it may be
    ;; followed by anything; otherwise it needs whitespace or a flow indicator.
    (define (value-colon? json-like?)
      (and (at? #\:)
           (or json-like?
               (let ([d (ch (+ pos 1))]) (or (blank-or-end? d) (flow-indicator? d))))))

    (define (flow-seq parent)
      (let ([open pos])
        (set! pos (+ pos 1))
        (enter!)
        (let loop ([items '()])
          (flow-skip! parent)
          (cond
            [(at? #\]) (set! pos (+ pos 1)) (leave!) (count! 1 open) (list->vector (reverse items))]
            [(not (cur)) (fail-at open "unterminated flow sequence")]
            [(and (at? #\?) (blank-or-end? (ch (+ pos 1)))) (unsupported-at pos "explicit mapping keys (? key)")]
            [(and (at? #\:) (or (blank-or-end? (ch (+ pos 1))) (flow-indicator? (ch (+ pos 1)))))
             (unsupported-at pos "empty mapping keys")]
            [else
             (let ([start pos])
               (let-values ([(v key json-like?) (flow-item parent)])
                 (skip-spaces!)
                 (let ([item
                        (if (value-colon? json-like?)
                            ;; [a: 1] is a sequence holding a one-pair mapping
                            (begin
                              (unless key (unsupported-at start "collections or aliases as mapping keys"))
                              (set! pos (+ pos 1))
                              (enter!) ; chez-formats-bhx.3: the pair mapping is a level, as in measure
                              (flow-skip! parent)
                              (let ([value (if (or (at? #\,) (at? #\])) null
                                               (let-values ([(v k j) (flow-item parent)]) v))])
                                (leave!)
                                (count! 1 start)
                                (list (cons key value))))
                            v)])
                   (flow-skip! parent)
                   (cond
                     [(at? #\,) (set! pos (+ pos 1)) (loop (cons item items))]
                     [(at? #\]) (loop (cons item items))]
                     [(not (cur)) (fail-at open "unterminated flow sequence")]
                     [else (fail "expected , or ] in a flow sequence")]))))]))))

    (define (flow-map parent)
      (let ([open pos] [m (new-mapping)])
        (set! pos (+ pos 1))
        (enter!)
        (let loop ()
          (flow-skip! parent)
          (cond
            [(at? #\}) (set! pos (+ pos 1)) (leave!) (count! 1 open) (finish-mapping m)]
            [(not (cur)) (fail-at open "unterminated flow mapping")]
            [(and (at? #\?) (blank-or-end? (ch (+ pos 1)))) (unsupported-at pos "explicit mapping keys (? key)")]
            [(and (at? #\:) (or (blank-or-end? (ch (+ pos 1))) (flow-indicator? (ch (+ pos 1)))))
             (unsupported-at pos "empty mapping keys")]
            [else
             (let ([start pos] [plain? (plain-start? pos #t)])
               (let-values ([(v key json-like?) (flow-item parent)])
                 (unless key (unsupported-at start "collections or aliases as mapping keys"))
                 (flow-skip! parent)
                 (let ([value (if (value-colon? json-like?)
                                  (begin
                                    (set! pos (+ pos 1))
                                    (flow-skip! parent)
                                    (if (or (at? #\,) (at? #\})) null
                                        (let-values ([(v k j) (flow-item parent)]) v)))
                                  null)])
                   (add-entry! m key plain? value start)
                   (flow-skip! parent)
                   (cond
                     [(at? #\,) (set! pos (+ pos 1)) (loop)]
                     [(at? #\}) (loop)]
                     [(not (cur)) (fail-at open "unterminated flow mapping")]
                     [else (fail "expected , or } in a flow mapping")]))))]))))

    ;; ---- mappings (shared by block and flow)

    ;; Entries newest first; merges are (merge value . pos).
    (define (new-mapping) (vector '() (make-hashtable string-hash string=?)))

    (define (add-entry! m key plain? value at)
      (if (and plain? (string=? key "<<"))
          (vector-set! m 0 (cons (cons 'merge (cons value at)) (vector-ref m 0)))
          (begin
            (when (hashtable-contains? (vector-ref m 1) key) (fail-at at "duplicate key ~a" (abbreviate key))) ; chez-formats-bhx.3
            (hashtable-set! (vector-ref m 1) key #t)
            (vector-set! m 0 (cons (cons key value) (vector-ref m 0))))))

    ;; Builds the alist. Merged entries go where the << was, unless the
    ;; mapping (or an earlier merge) already has the key.
    (define (finish-mapping m)
      (let ([explicit (vector-ref m 1)] [taken (make-hashtable string-hash string=?)])
        (let loop ([entries (reverse (vector-ref m 0))] [acc '()])
          (cond
            [(null? entries) (reverse acc)]
            [(eq? (caar entries) 'merge)
             (let* ([value (cadar entries)] [at (cddar entries)]
                    [sources (cond
                               [(and (list? value) (for-all pair? value)) (list value)]
                               [(and (vector? value)
                                     (for-all (lambda (x) (and (list? x) (for-all pair? x))) (vector->list value)))
                                (vector->list value)]
                               [else (fail-at at "the value of << must be a mapping or a sequence of mappings")])])
               (loop (cdr entries)
                     (fold-left
                       (lambda (acc source)
                         (fold-left
                           (lambda (acc e)
                             (if (or (hashtable-contains? explicit (car e)) (hashtable-contains? taken (car e)))
                                 acc
                                 (begin (hashtable-set! taken (car e) #t) (cons e acc))))
                           acc source))
                       acc sources)))]
            [else (loop (cdr entries) (cons (car entries) acc))]))))

    ;; ---- block structure

    ;; After "key:", "- " or "---": the node on the rest of this line, or on
    ;; the following lines. MODE is value, entry or doc.
    (define (node-after-indicator parent mode)
      (skip-spaces!)
      (if (rest-of-line-empty?)
          (next-lines-node parent (eq? mode 'value) #f #f pos)
          (block-node parent mode #f #f (eq? mode 'value))))

    ;; The node on the next lines, if it is indented more than PARENT (or,
    ;; when COMPACT-OK?, is a sequence at PARENT's indentation: a sequence
    ;; under a mapping key). Otherwise the node is empty.
    (define (next-lines-node parent compact-ok? anchor tag at)
      (skip-to-next-content!)
      (let ([indent (line-indent pos)])
        (cond
          [(or (not (cur)) (doc-marker-here?)) (anchor! anchor (empty-value tag at))]
          [(or (> indent parent) (and compact-ok? (= indent parent) (seq-entry-here?)))
           (block-node parent 'fresh anchor tag compact-ok?)]
          [else (anchor! anchor (empty-value tag at))])))

    ;; A node starting at pos. ANCHOR and TAG come from previous lines.
    ;; MODE: fresh (first thing on its line), entry (after "- "), value
    ;; (after "key: "), doc (after "--- "); block collections can't start on
    ;; the line of a value or of "---".
    (define (block-node parent mode anchor tag compact-ok?)
      (let* ([start pos] [c (col-of pos)] [inline? (memq mode '(value doc))])
        (define (one-of x y what)
          (when (and x y) (fail-at start "a node can have only one ~a" what))
          (or x y))
        (let-values ([(a2 t2) (read-props)])
          (cond
            [(and (at? #\:) (blank-or-end? (ch (+ pos 1))))
             (unsupported-at pos "empty mapping keys")]
            [(and (at? #\?) (blank-or-end? (ch (+ pos 1))))
             (unsupported-at pos "explicit mapping keys (? key)")]
            [(and (or a2 t2) (rest-of-line-empty?))
             ;; properties alone at the end of the line: the node follows
             (next-lines-node parent compact-ok? (one-of anchor a2 "anchor") (one-of tag t2 "tag") start)]
            [(seq-entry-here?)
             (when inline? (fail "a block sequence can't start on this line"))
             (when (or a2 t2) (fail "properties of a block sequence go on the line before it"))
             (check-indent!)
             (check-collection-tag tag 'seq start)
             (anchor! anchor (block-sequence (col-of pos)))]
            [(and (not inline?) (implicit-key-ahead?))
             ;; a block mapping; properties on this line belong to its first key
             (check-indent!)
             (check-collection-tag tag 'map start)
             (anchor! anchor (block-mapping c a2 t2))]
            [else
             (let ([v (block-value parent (or tag t2) start (or anchor a2 tag t2))])
               (one-of tag t2 "tag")
               (anchor! (one-of anchor a2 "anchor") v))]))))

    ;; A scalar, flow collection or alias in block context.
    (define (block-value parent tag start has-props?)
      (let ([vstart pos])
        (define (not-a-key! v)
          (skip-spaces!)
          (when (and (at? #\:) (blank-or-end? (ch (+ pos 1))))
            (unsupported-at vstart "collections or aliases as mapping keys"))
          v)
        (if (or (at? #\|) (at? #\>))
            ;; a block scalar ends at the start of a line: nothing to check after it
            (begin
              (count! 1 vstart)
              (scalar-value (read-block-scalar parent) #f tag vstart))
            (let ([v (cond
                       [(or (at? #\[) (at? #\{))
                        (check-collection-tag tag (if (at? #\[) 'seq 'map) vstart)
                        (not-a-key! (if (at? #\[) (flow-seq parent) (flow-map parent)))]
                       [(at? #\*)
                        (let ([v (not-a-key! (alias!))])
                          (when has-props? (fail-at start "an alias can't have an anchor or a tag"))
                          v)]
                       [(at? #\")
                        (count! 1 vstart)
                        (scalar-value (read-double-quoted parent) #f tag vstart)]
                       [(at? #\')
                        (count! 1 vstart)
                        (scalar-value (read-single-quoted parent) #f tag vstart)]
                       [(plain-start? pos #f)
                        (count! 1 vstart)
                        (scalar-value (read-plain parent #f) #t tag vstart)]
                       [else (fail "unexpected character ~s" (cur))])])
              (skip-spaces!)
              (cond
                [(rest-of-line-empty?) v]
                [(at? #\:) (fail "a mapping can't start on this line")]
                [else (fail "unexpected text after a value")])))))

    ;; Is there "key:" (a single-line plain or quoted scalar, then ":" and
    ;; whitespace) at pos?
    (define (implicit-key-ahead?)
      (let ([end (cond
                   [(or (at? #\") (at? #\'))
                    (let ([q (cur)])
                      (let loop ([j (+ pos 1)])
                        (let ([c (ch j)])
                          (cond
                            [(line-end? c) #f]
                            [(and (char=? q #\") (char=? c #\\)) (loop (+ j 2))]
                            [(and (char=? q #\') (char=? c #\') (eqv? (ch (+ j 1)) #\')) (loop (+ j 2))]
                            [(char=? c q) (+ j 1)]
                            [else (loop (+ j 1))]))))]
                   [(plain-start? pos #f) (plain-segment-end pos #f)]
                   [else #f])])
        (and end
             (let loop ([j end]) (if (space? (ch j)) (loop (+ j 1)) (and (eqv? (ch j) #\:) (blank-or-end? (ch (+ j 1)))))))))

    ;; Reads "key" up to its ":" (consumed). Returns (values key plain?).
    (define (read-key)
      (let ([start pos])
        (cond
          [(or (at? #\[) (at? #\{) (at? #\*)) (unsupported-at pos "collections or aliases as mapping keys")]
          [(and (at? #\?) (blank-or-end? (ch (+ pos 1)))) (unsupported-at pos "explicit mapping keys (? key)")]
          [(seq-entry-here?) (fail "expected a mapping key, found a sequence entry")]
          [(and (at? #\:) (blank-or-end? (ch (+ pos 1)))) (unsupported-at pos "empty mapping keys")]
          [(not (implicit-key-ahead?)) (fail "expected a mapping key (key: value)")])
        (let-values ([(key plain?)
                      (cond
                        [(at? #\") (values (read-double-quoted -1) #f)]
                        [(at? #\') (values (read-single-quoted -1) #f)]
                        [else (let ([end (trim-end (plain-segment-end pos #f) pos)])
                                (let ([k (substring text pos end)]) (set! pos end) (values k #t)))])])
          (skip-spaces!)
          (set! pos (+ pos 1)) ; the ":"
          (values key plain?))))

    (define (block-mapping c key-anchor key-tag)
      (let ([m (new-mapping)] [open pos])
        (enter!)
        (let loop ([key-anchor key-anchor] [key-tag key-tag])
          (let ([start pos])
            (let-values ([(key plain?) (read-key)])
              (when (and key-tag (not (memq key-tag '(str nonspecific))))
                (fail-at start "mapping keys are always strings; a key can't have the !!~a tag" key-tag))
              (anchor! key-anchor key)
              (count! 1 start)
              (add-entry! m key (and plain? (not key-tag)) (node-after-indicator c 'value) start)))
          (skip-to-next-content!)
          (if (or (not (cur)) (doc-marker-here?) (< (col-of pos) c))
              (begin (leave!) (count! 1 open) (finish-mapping m))
              (begin
                (unless (= (col-of pos) c) (fail "unexpected indentation"))
                (check-indent!)
                (let-values ([(a t) (read-props)])
                  (loop a t)))))))

    (define (block-sequence c)
      (let ([open pos])
        (enter!)
        (let loop ([items '()])
          (set! pos (+ pos 1)) ; the "-"
          (let ([items (cons (node-after-indicator c 'entry) items)])
            (skip-to-next-content!)
            (cond
              [(or (not (cur)) (doc-marker-here?) (< (col-of pos) c)
                   (and (= (col-of pos) c) (not (seq-entry-here?))))
               (leave!) (count! 1 open) (list->vector (reverse items))]
              [(> (col-of pos) c) (fail "unexpected indentation")]
              [else (check-indent!) (loop items)])))))

    ;; ---- documents

    (define yaml-directive? #f)
    (define (directive!)
      (let* ([start pos]
             [eol (let loop ([j pos]) (if (line-end? (ch j)) j (loop (+ j 1))))]
             [line (substring text pos eol)])
        (cond
          [(and (>= (string-length line) 5) (string=? (substring line 0 5) "%TAG "))
           (unsupported-at start "%TAG directives")]
          [(and (>= (string-length line) 6) (string=? (substring line 0 6) "%YAML "))
           (set! pos (+ pos 6))
           (skip-spaces!)
           (let ([vend (name-end pos)])
             (let ([version (substring text pos vend)])
               (unless (let ([dot (let loop ([i 0]) (cond [(= i (string-length version)) #f]
                                                           [(char=? (string-ref version i) #\.) i]
                                                           [else (loop (+ i 1))]))])
                         (and dot (digits? version 0 dot dec?)
                              (digits? version (+ dot 1) (string-length version) dec?)))
                 (fail "invalid %YAML version ~a" (abbreviate version))) ; chez-formats-bhx.3
               (unless (string=? (substring version 0 2) "1.")
                 (fail "unsupported YAML version ~a" version))
               (when yaml-directive? (fail-at start "duplicate %YAML directive"))
               (set! yaml-directive? #t)
               (set! pos vend)
               (skip-spaces!)
               (unless (rest-of-line-empty?) (fail "unexpected text after the %YAML directive"))
               (skip-comment!)))]
          [else (set! pos eol)]))) ; reserved directives are ignored

    (define (document-end!)
      ;; after a document: "...", "---", or the end of input
      (skip-to-next-content!)
      (cond
        [(not (cur)) #t]
        [(marker-at? pos "...")
         (set! pos (+ pos 3))
         (skip-spaces!)
         (unless (rest-of-line-empty?) (fail "unexpected text after ..."))
         #t]
        [(marker-at? pos "---") #t]
        [else (fail "expected the end of the document")]))

    (let loop ([docs '()])
      (skip-to-next-content!)
      (cond
        [(not (cur)) (reverse docs)]
        [(marker-at? pos "...") (set! pos (+ pos 3)) (loop docs)]
        [else
         (let ([directives?
                (let dloop ([seen #f])
                  (if (and (at? #\%) (= (col-of pos) 0))
                      (begin (directive!) (skip-to-next-content!) (dloop #t))
                      seen))])
           (when (and directives? (not (marker-at? pos "---")))
             (fail "expected --- after directives"))
           (hashtable-clear! anchors)
           (set! yaml-directive? #f)
           (let* ([start pos]
                  [value (if (marker-at? pos "---")
                             (begin (set! pos (+ pos 3)) (node-after-indicator -1 'doc))
                             (block-node -1 'fresh #f #f #f))])
             (document-end!)
             (loop (cons (cons value start) docs))))])))

  ;; -------------------------------------------------------------- serializer

  ;; Block style throughout: mappings as "key: value", sequences as "- item",
  ;; empty collections as {} and []. Strings are plain when that reads back
  ;; as the same string, else double-quoted. Dates are written as strings.

  (define (yaml-serialize-string value . options)
    (call-with-string-output-port
      (lambda (port) (apply yaml-serialize-port value port options))))

  (define (yaml-serialize-port value port . options)
    (let ([o (parse-options 'yaml-serialize-port options '((all-documents . #f)))])
      (if (option-ref o 'all-documents)
          (begin
            (unless (vector? value)
              (raise-serialize-error 'yaml "with 'all-documents, expected a vector of documents"))
            (vector-for-each
              (lambda (doc) (put-string port "---\n") (write-document doc port))
              value))
          (write-document value port))))

  (define (mapping? v) (and (list? v) (for-all (lambda (e) (and (pair? e) (string? (car e)))) v)))

  (define (write-document v port)
    (cond
      [(and (mapping? v) (pair? v)) (write-mapping v 0 port)]
      [(and (vector? v) (> (vector-length v) 0)) (write-sequence v 0 port)]
      [else (put-string port (scalar->yaml v)) (newline port)]))

  (define (indent! port k) (put-string port (make-string k #\space)))

  ;; Writes a nested value after "key:" or "- ".
  (define (write-nested v indent port after-dash?)
    (cond
      [(and (mapping? v) (pair? v))
       (if after-dash?
           (write-mapping v (+ indent 2) port #t)
           (begin (newline port) (write-mapping v (+ indent 2) port)))]
      [(and (vector? v) (> (vector-length v) 0))
       (if after-dash?
           (write-sequence v (+ indent 2) port #t)
           (begin (newline port) (write-sequence v (+ indent 2) port)))]
      [else (put-char port #\space) (put-string port (scalar->yaml v)) (newline port)]))

  ;; FIRST-INLINE?: the first line continues a "- " already written.
  (define write-mapping
    (case-lambda
      [(m indent port) (write-mapping m indent port #f)]
      [(m indent port first-inline?)
       (let loop ([es m] [first? #t])
         (unless (null? es)
           (unless (and first? first-inline?) (indent! port indent))
           (put-string port (key->yaml (caar es)))
           (put-char port #\:)
           (write-nested (cdar es) indent port #f)
           (loop (cdr es) #f)))]))

  (define write-sequence
    (case-lambda
      [(v indent port) (write-sequence v indent port #f)]
      [(v indent port first-inline?)
       (let ([n (vector-length v)])
         (do ([i 0 (+ i 1)]) ((= i n))
           (unless (and (= i 0) first-inline?) (indent! port indent))
           (put-char port #\-)
           (let ([x (vector-ref v i)])
             (if (or (and (mapping? x) (pair? x)) (and (vector? x) (> (vector-length x) 0)))
                 (begin (put-char port #\space) (write-nested x indent port #t))
                 (write-nested x indent port #f)))))]))

  (define (scalar->yaml v)
    (cond
      [(string? v) (if (and (plain-safe? v) (string? (resolve v))) v (quote-string v))]
      [(boolean? v) (if v "true" "false")]
      [(null-value? v) "null"]
      [(and (integer? v) (exact? v)) (number->string v)]
      [(flonum? v)
       (cond
         [(nan? v) ".nan"]
         [(infinite? v) (if (positive? v) ".inf" "-.inf")]
         [else (flonum->decimal v)])] ; chez-formats-bhx.3
      [(datetime? v) (datetime->string v)]
      [(null? v) "{}"]
      [(vector? v) "[]"]
      [else (raise-serialize-error 'yaml "can't write ~s as YAML" v)]))

  ;; "<<" would read back as a merge key.
  (define (key->yaml k) (if (and (plain-safe? k) (not (string=? k "<<"))) k (quote-string k)))

  ;; Text that a reader takes back as the same characters in plain style.
  (define (plain-safe? s)
    (let ([n (string-length s)])
      (and (> n 0)
           ;; "--- x" or "..." at the start of a line would be document markers
           (not (and (>= n 3) (member (substring s 0 3) '("---" "..."))))
           (let ([c (string-ref s 0)])
             (and (not (memv c '(#\- #\? #\: #\, #\[ #\] #\{ #\} #\# #\& #\* #\! #\| #\> #\' #\" #\% #\@ #\`)))
                  (not (char=? c #\space))))
           (not (char=? (string-ref s (- n 1)) #\space))
           (let loop ([i 0])
             (or (= i n)
                 (let ([c (string-ref s i)])
                   (and (not (memv c '(#\, #\[ #\] #\{ #\})))
                        (let ([code (char->integer c)])
                          (and (>= code 32) (not (= code 127)) (not (memv code '(#x85 #x2028 #x2029 #xFEFF)))))
                        (not (and (char=? c #\:) (or (= (+ i 1) n) (char=? (string-ref s (+ i 1)) #\space))))
                        (not (and (char=? c #\#) (> i 0) (char=? (string-ref s (- i 1)) #\space)))
                        (loop (+ i 1)))))))))

  (define (quote-string s)
    (call-with-string-output-port
      (lambda (p)
        (put-char p #\")
        (string-for-each
          (lambda (c)
            (case c
              [(#\") (put-string p "\\\"")]
              [(#\\) (put-string p "\\\\")]
              [(#\newline) (put-string p "\\n")]
              [(#\tab) (put-string p "\\t")]
              [(#\return) (put-string p "\\r")]
              [else
               (let ([n (char->integer c)])
                 (cond
                   [(or (< n 32) (= n 127) (= n #x85) (= n #x2028) (= n #x2029) (= n #xFEFF))
                    (fprintf p "\\u~4,'0x" n)]
                   [else (put-char p c)]))]))
          s)
        (put-char p #\")))))
