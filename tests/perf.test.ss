;; chez-formats-sed.3
;; Performance smoke tests. The limits are generous (several times the times
;; measured on a laptop, see README) so that slow CI machines pass; they catch
;; accidental quadratic behaviour, not small slowdowns. `just bench` prints
;; the times.
(import (chezscheme) (chun test) (formats common) (formats csv) (formats-test support))

(define (elapsed-ms thunk)
  (let ([t0 (real-time)])
    (thunk)
    (- (real-time) t0)))

(define (report what ms)
  (when (getenv "BENCH") (printf "BENCH ~a: ~a ms~%" what ms)))

;; About 11 MB: 120,000 rows of 6 fields, some quoted with embedded quotes,
;; commas and newlines.
(define (big-csv)
  (call-with-string-output-port
    (lambda (p)
      (put-string p "id,name,email,amount,comment,date\r\n")
      (do ([i 0 (+ i 1)]) ((= i 120000))
        (fprintf p "~a,user number ~a,user~a@example.com,~a.~a,\"said \"\"hi, there\"\"\nand left\",2026-12-~a\r\n"
                 i i i (* i 7) (mod i 100) (+ 10 (mod i 18)))))))

(describe "performance"
  (test-timeout 120000 "stream a 10 MB CSV file"
    (let* ([text (big-csv)]
           [path (temp-file "big.csv" text)]
           [rows 0]
           [ms (elapsed-ms
                 (lambda ()
                   (call-with-input-file/utf8 path
                     (lambda (port)
                       (csv-for-each (lambda (record) (set! rows (+ rows 1))) port 'header #t)))))])
      (delete-file path)
      (report (format "CSV ~,1f MB, ~a records" (/ (string-length text) 1e6) rows) ms)
      (assert-true (>= (string-length text) 10000000))
      (assert-equal 120000 rows)
      (assert-true (< ms 30000)))))
