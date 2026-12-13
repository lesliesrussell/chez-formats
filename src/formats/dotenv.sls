;; chez-formats-sed.2
;; (formats dotenv): .env files.
;;
;; Result: an alist (("KEY" . "value") ...) in file order. A key defined twice
;; keeps its first position and its last value.
;;
;; Dialect (see README for examples):
;;   - blank lines and lines starting with # are ignored
;;   - KEY=value, optionally preceded by `export `; spaces around = are allowed
;;   - KEY is [A-Za-z_][A-Za-z0-9_.-]*
;;   - unquoted value: rest of the line, trimmed; " #" starts a comment;
;;     backslashes are literal; $VAR and ${VAR} expand
;;   - 'single quotes': literal, one line, no expansion
;;   - "double quotes": may span lines; escapes \n \r \t \" \\ \$ (any other
;;     backslash is kept as is); $VAR and ${VAR} expand
;;   - after a closing quote only spaces and a # comment may follow
;;   - expansion: $NAME, ${NAME}, ${NAME:-default} (unset or empty),
;;     ${NAME-default} (unset); the default is literal text. A name refers to
;;     an earlier definition in the file, else the environment, else "".
;;   - CRLF line endings are accepted; a UTF-8 BOM is skipped
(library (formats dotenv)
  (export dotenv-parse-string dotenv-parse-port dotenv-parse-file
          dotenv-serialize-string dotenv-serialize-port
          dotenv-load!)
  (import (chezscheme) (formats common))

  (define parse-defaults
    ;; expand: expand $VAR references
    ;; environment: name -> string or #f, for names not defined in the file
    `((expand . #t) (environment . ,getenv)))

  (define (dotenv-parse-string text . options)
    (apply dotenv-parse-port (open-string-input-port text) options))

  (define (dotenv-parse-file path . options)
    (call-with-input-file/utf8 path
      (lambda (port) (apply dotenv-parse-port port options))))

  (define (dotenv-parse-port port . options)
    (let ([o (parse-options 'dotenv-parse-port options parse-defaults)])
      (parse port (option-ref o 'expand) (option-ref o 'environment) #f)))

  ;; ------------------------------------------------------------------ parser

  (define (parse port expand? environment env-first?)
    (let ([s (make-source port)] [result '()]
          [index (make-hashtable string-hash string=?)]) ; chez-formats-bhx.3: key -> entry in result
      (define (fail message . args)
        (apply raise-parse-error 'dotenv (source-line s) (source-column s) message args))
      (define (peek) (source-peek s))
      (define (next!) (source-next! s))
      (define (at? c) (eqv? (peek) c))
      (define (blank? c) (and (char? c) (memv c '(#\space #\tab))))
      (define (skip-blanks!) (when (blank? (peek)) (next!) (skip-blanks!)))
      (define (line-end? c) (or (eof-object? c) (memv c '(#\newline #\return))))

      ;; Consumes the end of a line: LF, CRLF or end of input.
      (define (end-line!)
        (cond
          [(eof-object? (peek)) (void)]
          [(at? #\newline) (next!)]
          [(and (at? #\return) (eqv? (source-peek-at s 1) #\newline)) (next!) (next!)]
          [else (fail "unexpected character ~s" (peek))]))

      (define (skip-comment!)
        (let loop () (unless (line-end? (peek)) (next!) (loop))))

      (define (lookup name)
        (let ([own (hashtable-ref index name #f)] [env (environment name)]) ; chez-formats-bhx.3
          (cond
            [(and env-first? env) env]
            [own (cdr own)]
            [else env])))

      ;; chez-formats-bhx.3: ASCII only, as documented and as shells accept
      (define (ascii-digit? c) (char<=? #\0 c #\9))
      (define (name-start? c)
        (and (char? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\_))))
      (define (name-char? c)
        (and (char? c) (or (name-start? c) (ascii-digit? c) (memv c '(#\. #\-)))))

      ;; Keys may contain . and -; names in $NAME references may not, so that
      ;; "$A-$B" and "${A-default}" work as in the shell.
      (define (var-char? c) (and (char? c) (or (name-start? c) (ascii-digit? c))))

      (define (read-name char-ok? what)
        (unless (name-start? (peek))
          (if (line-end? (peek))
              (fail "expected ~a" what)
              (fail "invalid character ~s in ~a" (peek) what))) ; chez-formats-bhx.3
        (let loop ([acc '()])
          (if (char-ok? (peek))
              (loop (cons (next!) acc))
              (list->string (reverse acc)))))

      (define (read-key) (read-name name-char? "a key"))
      (define (read-var) (read-name var-char? "a variable name"))

      ;; After `$`: expands one reference and writes it to OUT.
      (define (expand! out)
        (cond
          [(at? #\{)
           (next!)
           (let* ([name (read-var)]
                  [value (lookup name)])
             (cond
               [(at? #\})
                (next!)
                (put-string out (or value ""))]
               [(or (at? #\-) (and (at? #\:) (eqv? (source-peek-at s 1) #\-)))
                (let ([if-empty? (at? #\:)])
                  (when if-empty? (next!))
                  (next!)
                  (let loop ([acc '()])
                    (cond
                      [(at? #\}) (next!)
                       (put-string out
                         (if (or (not value) (and if-empty? (string=? value "")))
                             (list->string (reverse acc))
                             value))]
                      [(line-end? (peek)) (fail "unterminated ${...}")]
                      [else (loop (cons (next!) acc))])))]
               [else (fail "expected } to close ${~a" name)]))]
          [(name-start? (peek))
           (put-string out (or (lookup (read-var)) ""))]
          [else (put-char out #\$)]))

      (define (unquoted-value)
        (let-values ([(out get) (open-string-output-port)])
          ;; TRAILING counts trailing blanks written; START? is true until the
          ;; first source character is consumed (chez-formats-bhx.3: not the
          ;; output position, which is still 0 after an empty expansion)
          (let loop ([trailing 0] [start? #t])
            (let ([c (peek)])
              (cond
                [(line-end? c)
                 (let ([v (get)]) (substring v 0 (- (string-length v) trailing)))]
                [(and (char=? c #\#) (or (positive? trailing) start?))
                 (skip-comment!)
                 (loop trailing #f)]
                [(and expand? (char=? c #\$)) (next!) (expand! out) (loop 0 #f)]
                [else
                 (next!)
                 (put-char out c)
                 (loop (if (blank? c) (+ trailing 1) 0) #f)])))))

      (define (single-quoted-value)
        (next!)
        (let loop ([acc '()])
          (let ([c (peek)])
            (cond
              [(line-end? c) (fail "unterminated single-quoted value")]
              [(char=? c #\') (next!) (list->string (reverse acc))]
              [else (loop (cons (next!) acc))]))))

      (define (double-quoted-value)
        (let ([line (source-line s)] [col (source-column s)])
          (next!)
          (let-values ([(out get) (open-string-output-port)])
            (let loop ()
              (let ([c (peek)])
                (cond
                  [(eof-object? c)
                   (raise-parse-error 'dotenv line col "unterminated double-quoted value")]
                  [(char=? c #\") (next!) (get)]
                  [(char=? c #\\)
                   (next!)
                   (let ([e (peek)])
                     (case e
                       [(#\n) (next!) (put-char out #\newline)]
                       [(#\r) (next!) (put-char out #\return)]
                       [(#\t) (next!) (put-char out #\tab)]
                       [(#\" #\\ #\$) (next!) (put-char out e)]
                       [else (put-char out #\\)]))
                   (loop)]
                  [(and expand? (char=? c #\$)) (next!) (expand! out) (loop)]
                  ;; CRLF inside a quoted value becomes LF.
                  [(and (char=? c #\return) (eqv? (source-peek-at s 1) #\newline))
                   (next!) (loop)]
                  [else (next!) (put-char out c) (loop)]))))))

      (define (after-quote!)
        (skip-blanks!)
        (cond
          [(at? #\#) (skip-comment!)]
          [(line-end? (peek)) (void)]
          [else (fail "unexpected ~s after closing quote" (peek))]))

      (define (define! key value)
        (let ([entry (hashtable-ref index key #f)]) ; chez-formats-bhx.3
          (if entry
              (set-cdr! entry value)
              (let ([entry (cons key value)])
                (hashtable-set! index key entry)
                (set! result (cons entry result))))))

      (define (export-prefix?)
        (and (at? #\e)
             (let loop ([i 0] [chars (string->list "export")])
               (if (null? chars)
                   (blank? (source-peek-at s i))
                   (and (eqv? (source-peek-at s i) (car chars)) (loop (+ i 1) (cdr chars)))))))

      (define (assignment!)
        (when (export-prefix?)
          (do ([i 0 (+ i 1)]) ((= i 6)) (next!))
          (skip-blanks!))
        (let ([key (read-key)])
          (skip-blanks!)
          (unless (at? #\=) (fail "expected = after ~a" key))
          (next!)
          (skip-blanks!)
          (let ([value (cond
                         [(at? #\') (let ([v (single-quoted-value)]) (after-quote!) v)]
                         [(at? #\") (let ([v (double-quoted-value)]) (after-quote!) v)]
                         [else (unquoted-value)])])
            (define! key value))))

      ;; RESULT is built newest first.
      (with-decoding-errors 'dotenv ; chez-formats-sed.4
        (lambda () (list (source-line s) (source-column s)))
        (lambda ()
          (source-skip-bom! s)
          (let loop ()
            (skip-blanks!)
            (cond
              [(eof-object? (peek)) (reverse result)]
              [(line-end? (peek)) (end-line!) (loop)]
              [(at? #\#) (skip-comment!) (end-line!) (loop)]
              [else (assignment!) (end-line!) (loop)]))))))

  ;; -------------------------------------------------------------- serializer

  ;; chez-formats-bhx.3: [A-Za-z_][A-Za-z0-9_.-]*, the keys the parser reads
  (define (valid-key? k)
    (define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\_)))
    (and (string? k) (> (string-length k) 0)
         (letter? (string-ref k 0))
         (for-all (lambda (c) (or (letter? c) (char<=? #\0 c #\9) (memv c '(#\. #\-))))
                  (string->list k))))

  (define (bare-safe? v)
    (and (> (string-length v) 0)
         (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c)
                                  (memv c '(#\_ #\. #\- #\/ #\: #\@ #\+ #\,))))
                  (string->list v))))

  ;; Writes KEY=value lines. Values that aren't plain words are double-quoted,
  ;; with $ escaped so that reading them back does not expand anything.
  (define (dotenv-serialize-port alist port)
    (unless (list? alist)
      (raise-serialize-error 'dotenv "expected an alist of strings, got ~s" alist))
    (for-each
      (lambda (entry)
        (unless (and (pair? entry) (valid-key? (car entry)))
          (raise-serialize-error 'dotenv "invalid entry ~s (keys are [A-Za-z_][A-Za-z0-9_.-]*)" entry))
        (unless (string? (cdr entry))
          (raise-serialize-error 'dotenv "value of ~a must be a string, got ~s" (car entry) (cdr entry)))
        (put-string port (car entry))
        (put-char port #\=)
        (let ([v (cdr entry)])
          (if (bare-safe? v)
              (put-string port v)
              (begin
                (put-char port #\")
                (string-for-each
                  (lambda (c)
                    (case c
                      [(#\") (put-string port "\\\"")]
                      [(#\\) (put-string port "\\\\")]
                      [(#\$) (put-string port "\\$")]
                      [(#\newline) (put-string port "\\n")]
                      [(#\return) (put-string port "\\r")]
                      [(#\tab) (put-string port "\\t")]
                      [else (put-char port c)]))
                  v)
                (put-char port #\"))))
        (put-char port #\newline))
      alist))

  (define (dotenv-serialize-string alist)
    (call-with-string-output-port (lambda (p) (dotenv-serialize-port alist p))))

  ;; ------------------------------------------------------------------- load!

  ;; Parses PATH and sets each variable in the process environment. Variables
  ;; that already exist are left alone unless 'override is #t; references in
  ;; the file then also see the existing value. Returns the alist that was
  ;; parsed.
  (define (dotenv-load! path . options)
    (let* ([o (parse-options 'dotenv-load! options
                '((override . #f) (expand . #t)))]
           [override? (option-ref o 'override)]
           [alist (call-with-input-file/utf8 path
                    (lambda (port) (parse port (option-ref o 'expand) getenv (not override?))))])
      (for-each
        (lambda (entry)
          (when (or override? (not (getenv (car entry))))
            (putenv (car entry) (cdr entry))))
        alist)
      alist)))
