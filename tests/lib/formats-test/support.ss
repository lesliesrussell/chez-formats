;; chez-formats-sed.2
;; Small helpers shared by the test files.
(library (formats-test support)
  (export error-position error-message temp-file)
  (import (chezscheme) (formats common))

  ;; (error-position (lambda () ...)) => (format line column) of the
  ;; &parse-error raised, or 'no-error. Any other exception propagates.
  (define (error-position thunk)
    (guard (c [(parse-error? c)
               (list (format-error-format c) (parse-error-line c) (parse-error-column c))])
      (thunk)
      'no-error))

  ;; The message of the &format-error raised by THUNK, or 'no-error.
  (define (error-message thunk)
    (guard (c [(format-error? c) (condition-message c)])
      (thunk)
      'no-error))

  ;; A fresh path in the system temp directory, with CONTENT written to it.
  (define counter 0)
  (define (temp-file name content)
    (set! counter (+ counter 1))
    (let ([path (format "~a/chez-formats-~a-~a-~a"
                        (or (getenv "TMPDIR") "/tmp") (random 1000000000) counter name)])
      (call-with-output-file/utf8 path (lambda (p) (put-string p content)))
      path)))
