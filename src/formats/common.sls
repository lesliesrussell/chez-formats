;; chez-formats-sed.1
;; (formats common): what every format shares.
;;
;;   - error conditions: &format-error, &parse-error (line, column), &serialize-error
;;   - the null value
;;   - date and time records (used by TOML)
;;   - option lists: (proc input 'key value ...)
;;   - a character source that tracks line and column while reading a port
(library (formats common)
  (export
    ;; errors
    &format-error format-error? format-error-format
    &parse-error parse-error? parse-error-line parse-error-column
    &serialize-error serialize-error?
    raise-parse-error raise-serialize-error format-error-report
    ;; null
    null null-value?
    ;; dates and times
    make-local-date local-date? local-date-year local-date-month local-date-day
    make-local-time local-time? local-time-hour local-time-minute local-time-second
    local-time-nanosecond
    make-local-datetime local-datetime? local-datetime-date local-datetime-time
    make-offset-datetime offset-datetime? offset-datetime-date offset-datetime-time
    offset-datetime-offset
    datetime? datetime->string
    ;; options
    parse-options option-ref
    ;; character source
    make-source source? source-peek source-peek-at source-next! source-line
    source-column source-eof? source-skip-bom!
    ;; file helpers
    call-with-input-file/utf8 call-with-output-file/utf8)
  (import (chezscheme))

  ;; ---------------------------------------------------------------- errors

  ;; Every error this library raises is a &format-error. FORMAT names the
  ;; format ('toml 'csv 'dotenv 'yaml).
  (define-condition-type &format-error &error
    make-format-error format-error?
    (format format-error-format))

  ;; Malformed input. LINE and COLUMN count from 1; the column counts characters.
  (define-condition-type &parse-error &format-error
    make-parse-error parse-error?
    (line parse-error-line)
    (column parse-error-column))

  ;; A value that the format cannot represent.
  (define-condition-type &serialize-error &format-error
    make-serialize-error serialize-error?)

  ;; The message stays short; the position lives in the condition fields and in
  ;; WHO ("toml:3:5"), so an uncaught error prints as
  ;;   Exception in toml:3:5: expected "="
  (define (raise-parse-error fmt line column message . args)
    (raise
      (condition
        (make-parse-error fmt line column)
        (make-who-condition (format "~a:~a:~a" fmt line column))
        (make-message-condition (if (null? args) message (apply format message args))))))

  (define (raise-serialize-error fmt message . args)
    (raise
      (condition
        (make-serialize-error fmt)
        (make-who-condition (format "~a" fmt))
        (make-message-condition (if (null? args) message (apply format message args))))))

  ;; "toml:3:5: expected \"=\"" for a parse error, "toml: message" otherwise.
  (define (format-error-report c)
    (let ([msg (if (message-condition? c) (condition-message c) "error")])
      (if (parse-error? c)
          (format "~a:~a:~a: ~a" (format-error-format c) (parse-error-line c)
                  (parse-error-column c) msg)
          (format "~a: ~a" (format-error-format c) msg))))

  ;; ------------------------------------------------------------------ null

  ;; Null is the symbol null, as in (chun json). No parser returns any other symbol.
  (define null 'null)
  (define (null-value? x) (eq? x 'null))

  ;; ------------------------------------------------------- dates and times

  ;; Records compare with equal? field by field (Chez's record-type-equal-procedure),
  ;; so parsed documents can be compared with equal?.
  (define-record-type local-date (fields year month day))
  (define-record-type local-time (fields hour minute second nanosecond))
  (define-record-type local-datetime (fields date time))
  ;; OFFSET is minutes east of UTC ("Z" and "+00:00" are both 0).
  (define-record-type offset-datetime (fields date time offset))

  (define (fields-equal . accessors)
    (lambda (a b equal?)
      (for-all (lambda (f) (equal? (f a) (f b))) accessors)))

  ;; (A definition, because R6RS library bodies allow no expressions here.)
  (define install-equal-procedures
    (begin
  (record-type-equal-procedure (record-type-descriptor local-date)
    (fields-equal local-date-year local-date-month local-date-day))
  (record-type-equal-procedure (record-type-descriptor local-time)
    (fields-equal local-time-hour local-time-minute local-time-second local-time-nanosecond))
  (record-type-equal-procedure (record-type-descriptor local-datetime)
    (fields-equal local-datetime-date local-datetime-time))
  (record-type-equal-procedure (record-type-descriptor offset-datetime)
    (fields-equal offset-datetime-date offset-datetime-time offset-datetime-offset))
      #t))

  (define (datetime? x)
    (or (local-date? x) (local-time? x) (local-datetime? x) (offset-datetime? x)))

  (define (pad n width)
    (let ([s (number->string n)])
      (if (< (string-length s) width)
          (string-append (make-string (- width (string-length s)) #\0) s)
          s)))

  (define (date->string d)
    (format "~a-~a-~a" (pad (local-date-year d) 4) (pad (local-date-month d) 2)
            (pad (local-date-day d) 2)))

  ;; Fractional seconds are written with trailing zeros removed.
  (define (time->string t)
    (let ([ns (local-time-nanosecond t)])
      (string-append
        (format "~a:~a:~a" (pad (local-time-hour t) 2) (pad (local-time-minute t) 2)
                (pad (local-time-second t) 2))
        (if (zero? ns)
            ""
            (let loop ([s (pad ns 9)])
              (if (char=? (string-ref s (- (string-length s) 1)) #\0)
                  (loop (substring s 0 (- (string-length s) 1)))
                  (string-append "." s)))))))

  (define (offset->string minutes)
    (if (zero? minutes)
        "Z"
        (format "~a~a:~a" (if (negative? minutes) "-" "+")
                (pad (quotient (abs minutes) 60) 2) (pad (remainder (abs minutes) 60) 2))))

  ;; RFC 3339 text, e.g. "1979-05-27T07:32:00-08:00".
  (define (datetime->string x)
    (cond
      [(local-date? x) (date->string x)]
      [(local-time? x) (time->string x)]
      [(local-datetime? x)
       (string-append (date->string (local-datetime-date x)) "T"
                      (time->string (local-datetime-time x)))]
      [(offset-datetime? x)
       (string-append (date->string (offset-datetime-date x)) "T"
                      (time->string (offset-datetime-time x))
                      (offset->string (offset-datetime-offset x)))]
      [else (assertion-violation 'datetime->string "not a date or time" x)]))

  ;; ---------------------------------------------------------------- options

  ;; Options are passed as alternating symbols and values:
  ;;   (csv-parse-string text 'delimiter #\; 'header #t)
  ;; ALLOWED is an alist of (key . default). Unknown keys are an error.
  (define (parse-options who args allowed)
    (let loop ([args args] [acc '()])
      (cond
        [(null? args)
         (map (lambda (entry) (or (assq (car entry) acc) entry)) allowed)]
        [(or (null? (cdr args)) (not (symbol? (car args))))
         (assertion-violation who "options must be key/value pairs, e.g. 'delimiter #\\;" args)]
        [(not (assq (car args) allowed))
         (assertion-violation who
           (format "unknown option ~s (known: ~s)" (car args) (map car allowed)))]
        [else (loop (cddr args) (cons (cons (car args) (cadr args)) acc))])))

  (define (option-ref options key)
    (cdr (assq key options)))

  ;; ------------------------------------------------------- character source

  ;; A port plus the position of the next character. LINE and COLUMN are
  ;; 1-based. AHEAD holds characters read from the port but not yet consumed,
  ;; for parsers that need more than one character of lookahead.
  (define-record-type source
    (fields port (mutable line) (mutable column) (mutable ahead))
    (protocol (lambda (new) (lambda (port) (new port 1 1 '())))))

  (define (source-peek s)
    (let ([ahead (source-ahead s)])
      (if (null? ahead) (lookahead-char (source-port s)) (car ahead))))

  ;; The character K positions ahead (0 = source-peek), or eof.
  (define (source-peek-at s k)
    (let fill ()
      (when (<= (length (source-ahead s)) k)
        (let ([c (get-char (source-port s))])
          (unless (eof-object? c)
            (source-ahead-set! s (append (source-ahead s) (list c)))
            (fill)))))
    (let ([ahead (source-ahead s)])
      (if (< k (length ahead)) (list-ref ahead k) (eof-object))))

  (define (source-next! s)
    (let ([c (let ([ahead (source-ahead s)])
               (if (null? ahead)
                   (get-char (source-port s))
                   (begin (source-ahead-set! s (cdr ahead)) (car ahead))))])
      (cond
        [(eof-object? c) c]
        [(char=? c #\newline)
         (source-line-set! s (+ (source-line s) 1))
         (source-column-set! s 1)
         c]
        [else (source-column-set! s (+ (source-column s) 1)) c])))

  (define (source-eof? s) (eof-object? (source-peek s)))

  ;; A UTF-8 byte order mark at the start is not part of the text.
  (define (source-skip-bom! s)
    (let ([c (source-peek s)])
      (when (and (char? c) (char=? c #\xFEFF))
        (source-next! s)
        (source-column-set! s 1))))

  ;; ------------------------------------------------------------ file helpers

  (define (utf8) (make-transcoder (utf-8-codec) (eol-style none)))

  (define (call-with-input-file/utf8 path proc)
    (let ([port (open-file-input-port path (file-options) (buffer-mode block) (utf8))])
      (call-with-values (lambda () (proc port))
        (lambda vals (close-port port) (apply values vals)))))

  (define (call-with-output-file/utf8 path proc)
    (let ([port (open-file-output-port path (file-options no-fail) (buffer-mode block) (utf8))])
      (call-with-values (lambda () (proc port))
        (lambda vals (close-port port) (apply values vals))))))
