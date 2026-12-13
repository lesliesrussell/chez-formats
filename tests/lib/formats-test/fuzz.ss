;; chez-formats-sed.2
;; Property-style fuzzing for parsers: every input must either parse or raise
;; a &format-error (no other exceptions). Hangs are caught by the calling
;; test's time limit (chun and the shim run each test in an engine, and Chez
;; engines can't nest, so this helper can't impose its own). To find the input
;; that hangs, rerun with FUZZ_VERBOSE=1: each input is printed to stderr first.
;;
;;   (fuzz-check parse alphabet samples)
;;
;; PARSE takes a string. Inputs are random strings over ALPHABET (a list of
;; strings, so multi-character tokens like "\"\"\"" are possible), every
;; prefix of each SAMPLE (truncated input), and samples with one random edit.
;; FUZZ_SEED and FUZZ_ITERATIONS in the environment change the defaults.
(library (formats-test fuzz)
  (export fuzz-check)
  (import (chezscheme) (formats common))

  (define (env-number name default)
    (let ([v (getenv name)]) (or (and v (string->number v)) default)))

  (define (random-input alphabet)
    (let ([n (random 40)] [k (length alphabet)])
      (apply string-append
        (let loop ([i 0] [acc '()])
          (if (= i n) acc (loop (+ i 1) (cons (list-ref alphabet (random k)) acc)))))))

  (define (mutate sample alphabet)
    (let ([n (string-length sample)])
      (if (= n 0)
          (random-input alphabet)
          (let ([i (random n)] [token (list-ref alphabet (random (length alphabet)))])
            (case (random 3)
              [(0) (string-append (substring sample 0 i) (substring sample (+ i 1) n))]
              [(1) (string-append (substring sample 0 i) token (substring sample i n))]
              [else (string-append (substring sample 0 i) token
                                   (substring sample (min n (+ i 1)) n))])))))

  ;; Runs (parse input). Returns #f if all is well, or a string describing
  ;; the failure.
  (define verbose? (getenv "FUZZ_VERBOSE"))

  (define (check-one parse input)
    (when verbose? (fprintf (current-error-port) "fuzz input: ~s~%" input))
    (guard (c [(format-error? c) #f]
              [else (format "non-format exception ~a for input ~s"
                            (if (condition? c)
                                (call-with-string-output-port (lambda (p) (display-condition c p)))
                                c)
                            input)])
      (parse input)
      #f))

  (define (fuzz-check parse alphabet samples)
    (random-seed (env-number "FUZZ_SEED" 20261213))
    (let ([iterations (env-number "FUZZ_ITERATIONS" 2000)])
      (define (try input)
        (let ([problem (check-one parse input)])
          (when problem (assertion-violation 'fuzz-check problem))))
      (for-each
        (lambda (sample)
          (do ([i 0 (+ i 1)]) ((> i (string-length sample)))
            (try (substring sample 0 i))))
        samples)
      (do ([i 0 (+ i 1)]) ((= i iterations))
        (try (random-input alphabet))
        (unless (null? samples)
          (try (mutate (list-ref samples (random (length samples))) alphabet)))))))
