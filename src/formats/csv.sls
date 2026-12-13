;; chez-formats-sed.3
;; (formats csv): RFC 4180 CSV, plus common practice.
;;
;; A row is a vector of strings. With 'header #t the first row names the
;; columns and each later row is a record: an alist (("name" . "value") ...)
;; in column order.
;;
;; Reading:
;;   - fields are separated by 'delimiter (default #\,; #\tab and #\; are common)
;;   - records end at LF, CRLF or CR; a final line ending is optional
;;   - a field that starts with " is quoted: it may contain the delimiter,
;;     line breaks (kept as written) and "" for a quote; after the closing quote
;;     only a delimiter or the end of the record may follow
;;   - a " inside an unquoted field is an ordinary character (common practice)
;;   - a UTF-8 byte order mark at the start is skipped
;;   - an empty line is a row with one empty field, unless 'skip-blank-lines #t
;;   - with 'header #t every record must have as many fields as the header,
;;     and header names must be unique
;;
;; Writing: fields that contain the delimiter, a quote, CR or LF are quoted;
;; records end with 'newline (default "\r\n", as RFC 4180 says).
(library (formats csv)
  (export csv-parse-string csv-parse-port csv-parse-file
          csv-serialize-string csv-serialize-port
          ;; streaming
          make-csv-reader csv-reader? csv-read csv-reader-header csv-for-each
          make-csv-writer csv-writer? csv-write)
  (import (chezscheme) (formats common))

  (define reader-defaults '((delimiter . #\,) (header . #f) (skip-blank-lines . #f)))
  (define writer-defaults '((delimiter . #\,) (header . #f) (newline . "\r\n")))

  (define (check-delimiter who d)
    (unless (and (char? d) (not (memv d '(#\" #\newline #\return))))
      (assertion-violation who "delimiter must be a character other than \" CR LF" d)))

  ;; ------------------------------------------------------------------ reader

  (define-record-type (csv-reader new-csv-reader csv-reader?)
    (fields port delimiter skip-blank?
            (mutable line) (mutable column) ; position of the next character
            (mutable header)                ; vector of names, or #f
            buffer)                         ; string output port for field text
    (protocol
      (lambda (new)
        (lambda (port delimiter skip-blank?)
          (new port delimiter skip-blank? 1 1 #f
               (call-with-values open-string-output-port (lambda (p get) (cons p get))))))))

  ;; (make-csv-reader port 'delimiter #\; 'header #t 'skip-blank-lines #t)
  ;; reads the header row (if asked) at once; rows come from csv-read.
  (define (make-csv-reader port . options)
    (let* ([o (parse-options 'make-csv-reader options reader-defaults)]
           [d (option-ref o 'delimiter)])
      (check-delimiter 'make-csv-reader d)
      (unless (textual-port? port)
        (assertion-violation 'make-csv-reader "expected a textual input port" port))
      (let ([r (new-csv-reader port d (option-ref o 'skip-blank-lines))])
        (with-decoding-errors 'csv (lambda () '(1 1)) ; chez-formats-sed.4
          (lambda ()
            (let ([c (lookahead-char port)])
              (when (and (char? c) (char=? c #\xFEFF)) (get-char port)))))
        (when (option-ref o 'header)
          (let* ([line (csv-reader-line r)] [row (read-row r)])
            (when (eof-object? row)
              (raise-parse-error 'csv 1 1 "expected a header row"))
            (let ([dup (first-duplicate row)]) ; chez-formats-bhx.3
              (when dup
                (raise-parse-error 'csv line 1 "duplicate column name ~a" (abbreviate dup))))
            (csv-reader-header-set! r row)))
        r)))

  ;; chez-formats-bhx.3: the first name in vector ROW seen twice, or #f; linear time
  (define (first-duplicate row)
    (let ([seen (make-hashtable string-hash string=?)] [n (vector-length row)])
      (let loop ([i 0])
        (and (< i n)
             (let ([name (vector-ref row i)])
               (cond
                 [(not (string? name)) (loop (+ i 1))] ; write-fields reports it
                 [(hashtable-contains? seen name) name]
                 [else (hashtable-set! seen name #t) (loop (+ i 1))]))))))

  (define (fail r message . args)
    (apply raise-parse-error 'csv (csv-reader-line r) (csv-reader-column r) message args))

  ;; The next row as a vector (or a record, in header mode), or eof.
  (define (csv-read r)
    (let* ([line (csv-reader-line r)] [row (read-row r)] [header (csv-reader-header r)])
      (if (or (eof-object? row) (not header))
          row
          (begin
            (unless (= (vector-length row) (vector-length header))
              (raise-parse-error 'csv line 1 "record has ~a field~a, the header has ~a"
                (vector-length row) (if (= 1 (vector-length row)) "" "s")
                (vector-length header)))
            (let loop ([i (- (vector-length row) 1)] [acc '()])
              (if (< i 0)
                  acc
                  (loop (- i 1) (cons (cons (vector-ref header i) (vector-ref row i)) acc))))))))

  ;; Calls PROC on each remaining row or record of PORT.
  (define (csv-for-each proc port . options)
    (let ([r (apply make-csv-reader port options)])
      (let loop ()
        (let ([row (csv-read r)])
          (unless (eof-object? row) (proc row) (loop))))))

  ;; chez-formats-sed.4: invalid UTF-8 becomes a parse error at its position.
  (define (read-row r)
    (with-decoding-errors 'csv
      (lambda () (list (csv-reader-line r) (csv-reader-column r)))
      (lambda () (read-row* r))))

  ;; Reads one record's fields. Position bookkeeping: COLUMN counts characters
  ;; on the current line; CR, LF and CRLF each end one line.
  (define (read-row* r)
    (let ([port (csv-reader-port r)]
          [delim (csv-reader-delimiter r)]
          [out (car (csv-reader-buffer r))]
          [take (cdr (csv-reader-buffer r))])
      (define (advance! c)
        (if (or (char=? c #\newline) (char=? c #\return))
            (begin (csv-reader-line-set! r (+ (csv-reader-line r) 1)) (csv-reader-column-set! r 1))
            (csv-reader-column-set! r (+ (csv-reader-column r) 1))))
      ;; Consumes a line ending at the port (CR, LF or CRLF).
      (define (end-line! c)
        (get-char port)
        (advance! c)
        (when (and (char=? c #\return) (eqv? (lookahead-char port) #\newline))
          (get-char port)))
      (define (unquoted)
        (let loop ()
          (let ([c (lookahead-char port)])
            (if (or (eof-object? c) (char=? c delim) (char=? c #\newline) (char=? c #\return))
                (take)
                (begin (get-char port) (advance! c) (put-char out c) (loop))))))
      (define (quoted)
        (let ([line (csv-reader-line r)] [col (csv-reader-column r)])
          (get-char port)
          (advance! #\")
          (let loop ()
            (let ([c (get-char port)])
              (cond
                [(eof-object? c) (raise-parse-error 'csv line col "unterminated quoted field")]
                [(char=? c #\")
                 (advance! c)
                 (if (eqv? (lookahead-char port) #\")
                     (begin (get-char port) (advance! c) (put-char out c) (loop))
                     (let ([n (lookahead-char port)])
                       (unless (or (eof-object? n) (char=? n delim)
                                   (char=? n #\newline) (char=? n #\return))
                         (fail r "unexpected ~s after closing quote" n))
                       (take)))]
                [else
                 (advance! c)
                 (put-char out c)
                 ;; CRLF is kept, and counts as one line break
                 (when (and (char=? c #\return) (eqv? (lookahead-char port) #\newline))
                   (put-char out (get-char port)))
                 (loop)])))))
      (let ([first (lookahead-char port)])
        (cond
          [(eof-object? first) first]
          [(or (char=? first #\newline) (char=? first #\return))
           (end-line! first)
           (if (csv-reader-skip-blank? r) (read-row* r) (vector ""))]
          [else
           (let loop ([fields '()])
             (let* ([field (if (eqv? (lookahead-char port) #\") (quoted) (unquoted))]
                    [fields (cons field fields)]
                    [c (lookahead-char port)])
               (cond
                 [(eof-object? c) (list->vector (reverse fields))]
                 [(char=? c delim) (get-char port) (advance! c) (loop fields)]
                 [else (end-line! c) (list->vector (reverse fields))])))]))))

  ;; ------------------------------------------------------------ whole input

  (define (csv-parse-port port . options)
    (let ([r (apply make-csv-reader port options)])
      (let loop ([rows '()])
        (let ([row (csv-read r)])
          (if (eof-object? row)
              (list->vector (reverse rows))
              (loop (cons row rows)))))))

  (define (csv-parse-string text . options)
    (apply csv-parse-port (open-string-input-port text) options))

  (define (csv-parse-file path . options)
    (call-with-input-file/utf8 path (lambda (port) (apply csv-parse-port port options))))

  ;; ------------------------------------------------------------------ writer

  (define-record-type (csv-writer new-csv-writer csv-writer?)
    (fields port delimiter newline (mutable header) records?))

  ;; (make-csv-writer port 'delimiter #\tab 'newline "\n" 'header #t)
  ;; 'header #t: rows are records (alists); the header comes from the first
  ;; record's keys. 'header #("a" "b"): written at once; records follow it.
  (define (make-csv-writer port . options)
    (let* ([o (parse-options 'make-csv-writer options writer-defaults)]
           [d (option-ref o 'delimiter)]
           [h (option-ref o 'header)]
           [w (new-csv-writer port d (option-ref o 'newline) #f (and h #t))])
      (check-delimiter 'make-csv-writer d)
      (unless (member (option-ref o 'newline) '("\r\n" "\n"))
        (assertion-violation 'make-csv-writer "newline must be \"\\r\\n\" or \"\\n\""
                             (option-ref o 'newline)))
      (when (vector? h) (write-header! w h))
      w))

  (define (write-header! w header)
    ;; chez-formats-bhx.3: a repeated name would lose data and can't be read back
    (let ([dup (first-duplicate header)])
      (when dup (raise-serialize-error 'csv "duplicate column name ~s" dup)))
    (csv-writer-header-set! w header)
    (write-fields w header))

  (define (write-fields w row)
    (let ([port (csv-writer-port w)] [d (csv-writer-delimiter w)] [n (vector-length row)])
      (when (= n 0) (raise-serialize-error 'csv "a row needs at least one field"))
      (do ([i 0 (+ i 1)]) ((= i n))
        (unless (= i 0) (put-char port d))
        (write-field port d (vector-ref row i)))
      (put-string port (csv-writer-newline w))))

  (define (write-field port d field)
    (unless (string? field)
      (raise-serialize-error 'csv "fields must be strings, got ~s" field))
    (if (or (exists (lambda (c) (or (char=? c d) (memv c '(#\" #\newline #\return))))
                    (string->list field))
            ;; chez-formats-bhx.3: the reader strips an unquoted leading BOM
            (and (> (string-length field) 0) (char=? (string-ref field 0) #\xFEFF)))
        (begin
          (put-char port #\")
          (string-for-each
            (lambda (c) (when (char=? c #\") (put-char port #\")) (put-char port c))
            field)
          (put-char port #\"))
        (put-string port field)))

  (define (record->row w record)
    (unless (and (list? record) (for-all (lambda (e) (and (pair? e) (string? (car e)))) record))
      (raise-serialize-error 'csv "expected a record (alist with string keys), got ~s" record))
    (unless (csv-writer-header w)
      (write-header! w (list->vector (map car record))))
    (let ([header (csv-writer-header w)])
      (unless (= (length record) (vector-length header))
        (raise-serialize-error 'csv "record ~s does not match the header ~s" record header))
      (vector-map
        (lambda (name)
          (let ([e (assoc name record)])
            (unless e (raise-serialize-error 'csv "record ~s has no ~s field" record name))
            (cdr e)))
        header)))

  ;; Writes one row (a vector of strings) or, for a writer made with 'header,
  ;; one record.
  (define (csv-write w row)
    (if (csv-writer-records? w)
        (write-fields w (record->row w row))
        (begin
          (unless (vector? row)
            (raise-serialize-error 'csv "expected a row (vector of strings), got ~s" row))
          (write-fields w row))))

  ;; ROWS is a vector (or list) of rows; with 'header #t, of records.
  (define (csv-serialize-port rows port . options)
    (let ([w (apply make-csv-writer port options)])
      (cond
        [(vector? rows) (vector-for-each (lambda (row) (csv-write w row)) rows)]
        [(list? rows) (for-each (lambda (row) (csv-write w row)) rows)]
        [else (raise-serialize-error 'csv "expected a vector of rows, got ~s" rows)])))

  (define (csv-serialize-string rows . options)
    (call-with-string-output-port
      (lambda (port) (apply csv-serialize-port rows port options)))))
