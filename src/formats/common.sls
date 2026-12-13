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
    flonum->decimal abbreviate ; chez-formats-bhx.3
    ;; options
    parse-options option-ref
    ;; character source
    make-source source? source-peek source-peek-at source-next! source-line
    source-column source-eof? source-skip-bom!
    ;; file helpers
    call-with-input-file/utf8 call-with-output-file/utf8
    with-decoding-errors) ; chez-formats-sed.4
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
  ;; chez-formats-bhx.3: constructors reject out-of-range fields, so every date
  ;; or time record can be written as RFC 3339 and read back unchanged
  (define (check-field who name v lo hi)
    (unless (and (fixnum? v) (<= lo v hi))
      (assertion-violation who (format "~a must be an integer from ~a to ~a" name lo hi) v)))
  (define (leap-year? y)
    (and (zero? (mod y 4)) (or (not (zero? (mod y 100))) (zero? (mod y 400)))))
  (define-record-type local-date
    (fields year month day)
    (protocol
      (lambda (new)
        (lambda (year month day)
          (check-field 'make-local-date "year" year 0 9999)
          (check-field 'make-local-date "month" month 1 12)
          (check-field 'make-local-date "day" day 1
            (case month [(2) (if (leap-year? year) 29 28)] [(4 6 9 11) 30] [else 31]))
          (new year month day)))))
  (define-record-type local-time
    (fields hour minute second nanosecond)
    (protocol
      (lambda (new)
        (lambda (hour minute second nanosecond)
          (check-field 'make-local-time "hour" hour 0 23)
          (check-field 'make-local-time "minute" minute 0 59)
          (check-field 'make-local-time "second" second 0 60)
          (check-field 'make-local-time "nanosecond" nanosecond 0 999999999)
          (new hour minute second nanosecond)))))
  (define-record-type local-datetime
    (fields date time)
    (protocol
      (lambda (new)
        (lambda (date time)
          (unless (local-date? date) (assertion-violation 'make-local-datetime "not a local-date" date))
          (unless (local-time? time) (assertion-violation 'make-local-datetime "not a local-time" time))
          (new date time)))))
  ;; OFFSET is minutes east of UTC ("Z" and "+00:00" are both 0).
  (define-record-type offset-datetime
    (fields date time offset)
    (protocol
      (lambda (new)
        (lambda (date time offset)
          (unless (local-date? date) (assertion-violation 'make-offset-datetime "not a local-date" date))
          (unless (local-time? time) (assertion-violation 'make-offset-datetime "not a local-time" time))
          (check-field 'make-offset-datetime "offset" offset -1439 1439)
          (new date time offset)))))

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
  ;; chez-formats-sed.4: print as #<local-date 1979-05-27>
  (for-each
    (lambda (rtd name)
      (record-writer rtd (lambda (r port wr) (fprintf port "#<~a ~a>" name (datetime->string r)))))
    (list (record-type-descriptor local-date) (record-type-descriptor local-time)
          (record-type-descriptor local-datetime) (record-type-descriptor offset-datetime))
    '(local-date local-time local-datetime offset-datetime))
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

  ;; chez-formats-bhx.3: decimal text for a finite flonum, always with a "." or
  ;; "e". Chez writes subnormals as "1e-310|45"; the "|" precision suffix is cut.
  (define (flonum->decimal x)
    (let* ([s (number->string x)]
           [bar (let loop ([i 0])
                  (cond [(= i (string-length s)) #f]
                        [(char=? (string-ref s i) #\|) i]
                        [else (loop (+ i 1))]))]
           [s (if bar (substring s 0 bar) s)])
      (if (exists (lambda (c) (memv c '(#\. #\e))) (string->list s))
          s
          (string-append s ".0"))))

  ;; chez-formats-bhx.3: input text quoted in an error message, cut to 40 characters
  (define (abbreviate text)
    (if (> (string-length text) 40)
        (format "~s..." (substring text 0 40))
        (format "~s" text)))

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
        ;; chez-formats-sed.4: lookahead stops at undecodable input; the error
        ;; is raised when the reader gets there
        (let ([c (guard (e [(i/o-decoding-error? e) (eof-object)]) (get-char (source-port s)))])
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

  ;; chez-formats-sed.4
  ;; Opens PATH as a textual port that decodes UTF-8 strictly. At an invalid
  ;; byte it first delivers the good characters before it, then raises an
  ;; i/o decoding error when the reader reaches the bad one, so the parser's
  ;; position points at it. (Chez's own transcoder raises when it fills its
  ;; buffer, which can be far ahead of the reader.)
  (define (open-utf8-input-file path)
    (let ([bin (open-file-input-port path)]
          [buf (make-bytevector 65536)]
          [pos 0] [end 0] [eof? #f] [port #f])
      ;; Makes at least 4 bytes available unless the file ends first.
      (define (fill!)
        (when (and (not eof?) (< (- end pos) 4))
          (bytevector-copy! buf pos buf 0 (- end pos))
          (set! end (- end pos))
          (set! pos 0)
          (let loop ()
            (when (< end (bytevector-length buf))
              (let ([n (get-bytevector-n! bin buf end (- (bytevector-length buf) end))])
                (if (eof-object? n)
                    (set! eof? #t)
                    (begin (set! end (+ end n)) (when (< (- end pos) 4) (loop)))))))))
      (define (cont k) ; continuation byte K after the lead byte, or #f
        (and (< (+ pos k) end)
             (let ([b (bytevector-u8-ref buf (+ pos k))])
               (and (<= #x80 b #xBF) (- b #x80)))))
      ;; Decodes the character at POS: returns (values char length), or #f.
      (define (decode)
        (let ([b0 (bytevector-u8-ref buf pos)])
          (cond
            [(< b0 #x80) (values (integer->char b0) 1)]
            [(<= #xC2 b0 #xDF)
             (let ([c1 (cont 1)])
               (if c1 (values (integer->char (+ (* (- b0 #xC0) 64) c1)) 2) (values #f 0)))]
            [(<= #xE0 b0 #xEF)
             (let ([c1 (cont 1)] [c2 (cont 2)])
               (if (and c1 c2
                        (not (and (= b0 #xE0) (< c1 #x20)))    ; overlong
                        (not (and (= b0 #xED) (>= c1 #x20))))  ; surrogate
                   (values (integer->char (+ (* (- b0 #xE0) 4096) (* c1 64) c2)) 3)
                   (values #f 0)))]
            [(<= #xF0 b0 #xF4)
             (let ([c1 (cont 1)] [c2 (cont 2)] [c3 (cont 3)])
               (if (and c1 c2 c3
                        (not (and (= b0 #xF0) (< c1 #x10)))    ; overlong
                        (not (and (= b0 #xF4) (>= c1 #x10))))  ; above U+10FFFF
                   (values (integer->char (+ (* (- b0 #xF0) 262144) (* c1 4096) (* c2 64) c3)) 4)
                   (values #f 0)))]
            [else (values #f 0)])))
      (define (read! str start count)
        (let loop ([i 0])
          (fill!)
          (if (or (= i count) (= pos end))
              i
              (let-values ([(c len) (decode)])
                (cond
                  [c (string-set! str (+ start i) c) (set! pos (+ pos len)) (loop (+ i 1))]
                  [(> i 0) i]
                  [else (raise (make-i/o-decoding-error port))])))))
      (set! port (make-custom-textual-input-port path read! #f #f (lambda () (close-port bin))))
      port))

  ;; chez-formats-sed.4
  ;; Runs THUNK, turning an invalid-UTF-8 i/o error into a parse error at the
  ;; position (POSITION) returns: a list (line column).
  (define (with-decoding-errors fmt position thunk)
    (guard (c [(i/o-decoding-error? c)
               (let ([p (position)])
                 (raise-parse-error fmt (car p) (cadr p) "invalid UTF-8"))])
      (thunk)))

  (define (call-with-input-file/utf8 path proc)
    (let ([port (open-utf8-input-file path)]) ; chez-formats-sed.4
      (call-with-values (lambda () (proc port))
        (lambda vals (close-port port) (apply values vals)))))

  (define (call-with-output-file/utf8 path proc)
    (let ([port (open-file-output-port path (file-options no-fail) (buffer-mode block)
                  (make-transcoder (utf-8-codec) (eol-style none)))])
      (call-with-values (lambda () (proc port))
        (lambda vals (close-port port) (apply values vals))))))
