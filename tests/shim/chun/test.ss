;; chez-formats-sed.1
;; A stand-in for chun's built-in (chun test), so the test files also run under
;; plain Chez:  chez --libdirs src:tests/lib:tests/shim --program tests/x.test.ss
;; Same API and assertion semantics. Under `chun test` this file is not used:
;; chun's own (chun test) is built in. It is a .ss file so that package
;; installers (chun, Akku), which install every .sls file, never pick it up.
(library (chun test)
  (export test describe assert-equal assert-true assert-false assert-raises
          test-skip test-only test-timeout
          test-failures) ; used by tests/run.ss only
  (import (chezscheme))

  (define-record-type assertion-failure (fields message))
  (define (fail fmt . args) (raise (make-assertion-failure (apply format fmt args))))

  (define-syntax assert-equal
    (syntax-rules ()
      [(_ expected actual)
       (let ([e expected] [a actual])
         (unless (equal? e a)
           (fail "assert-equal failed~%  expression: ~s~%  expected:   ~s~%  actual:     ~s"
                 'actual e a)))]))

  (define-syntax assert-true
    (syntax-rules ()
      [(_ expr)
       (let ([v expr])
         (unless v (fail "assert-true failed~%  expression: ~s~%  value:      ~s" 'expr v)))]))

  (define-syntax assert-false
    (syntax-rules ()
      [(_ expr)
       (let ([v expr])
         (when v (fail "assert-false failed~%  expression: ~s~%  value:      ~s" 'expr v)))]))

  (define-syntax assert-raises
    (syntax-rules ()
      [(_ expr)
       (unless (guard (c [#t #t]) expr #f)
         (fail "assert-raises failed: no exception~%  expression: ~s" 'expr))]))

  (define group-path (make-parameter '()))

  (define-syntax describe
    (syntax-rules ()
      [(_ name body ...)
       (parameterize ([group-path (append (group-path) (list name))]) body ... (void))]))

  (define-syntax test
    (syntax-rules ()
      [(_ name body ...) (run-test name (lambda () body ... (void)) #f #f)]))
  (define-syntax test-only
    (syntax-rules ()
      [(_ name body ...) (run-test name (lambda () body ... (void)) #f #f)]))
  (define-syntax test-skip
    (syntax-rules ()
      [(_ name body ...) (run-test name (lambda () body ... (void)) #t #f)]))
  (define-syntax test-timeout
    (syntax-rules ()
      [(_ ms name body ...) (run-test name (lambda () body ... (void)) #f ms)]))

  (define default-timeout-ms 5000)

  (define (now-ms)
    (let ([t (current-time 'time-monotonic)])
      (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))

  ;; #t when THUNK finished within MS milliseconds, #f when it ran out of time.
  (define (run-limited thunk ms)
    (let ([deadline (+ (now-ms) ms)])
      (let loop ([eng (make-engine thunk)])
        (eng 20000
             (lambda (ticks . vals) #t)
             (lambda (next) (if (> (now-ms) deadline) #f (loop next)))))))

  (define failed 0)
  (define passed 0)

  (define (note-failure!) (set! failed (+ failed 1)))
  (define (test-failures) failed)

  (define (condition->message c)
    (cond
      [(assertion-failure? c) (assertion-failure-message c)]
      [(condition? c) (call-with-string-output-port (lambda (p) (display-condition c p)))]
      [else (format "raised a non-condition: ~s" c)]))

  (define (run-test name thunk skip? ms)
    (let ([full (fold-right (lambda (p acc) (string-append p " > " acc)) name (group-path))]
          [t0 (now-ms)]
          [limit (or ms default-timeout-ms)])
      (if skip?
          (printf "SKIP ~a~%" full)
          (let ([message
                 (guard (c [(not (and (warning? c) (not (serious-condition? c))))
                            (condition->message c)])
                   (if (run-limited thunk limit)
                       #f
                       (format "timed out after ~a ms" limit)))])
            (cond
              [message
               (note-failure!)
               (printf "FAIL ~a (~ams)~%    ~a~%" full (- (now-ms) t0) message)]
              [else
               (set! passed (+ passed 1))
               (printf "PASS ~a (~ams)~%" full (- (now-ms) t0))]))))))
