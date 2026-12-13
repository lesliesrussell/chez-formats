;; chez-formats-sed.1
;; Runs test files under plain Chez Scheme and exits 1 if any test failed.
;;   chez --libdirs src:tests/lib:tests/shim --script tests/run.ss tests/*.test.ss
;; (`just test-chez` does this.) Each file runs as a top-level program.
(import (chezscheme) (only (chun test) test-failures))

(for-each
  (lambda (file)
    (printf "== ~a~%" file)
    (load-program file))
  (cdr (command-line)))
(printf "~a failed~%" (test-failures))
(exit (if (zero? (test-failures)) 0 1))
