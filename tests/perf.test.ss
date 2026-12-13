;; chez-formats-sed.3
;; Performance smoke tests. The limits are generous (several times the times
;; measured on a laptop, see README) so that slow CI machines pass; they catch
;; accidental quadratic behaviour, not small slowdowns. `just bench` prints
;; the times.
(import (chezscheme) (chun test) (formats common) (formats csv) (formats toml) (formats-test support))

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

;; chez-formats-sed.4
;; About 1.2 MB of TOML: 4,000 [[server]] tables with nested tables, arrays,
;; strings with escapes, dates and numbers of every kind.
(define (big-toml)
  (call-with-string-output-port
    (lambda (p)
      (put-string p "title = \"benchmark\"\n")
      (do ([i 0 (+ i 1)]) ((= i 4000))
        (fprintf p "\n[[server]]\nname = \"node-~a\"\nip = '10.0.~a.~a'\nport = ~a\nweight = ~a.5e-1
enabled = ~a\nstarted = 2026-12-13T08:~a:00.25-05:00\ntags = [\"a\", \"b\\tc\", 'd']\nmask = 0xFF_FF
note = \"\"\"\nline one\nline two \\\n  joined\"\"\"\nlimits = { cpu = ~a, mem = \"~aMi\", burst.max = ~a }
[server.meta]\nowner = \"team-~a\"\nlevels = [ [1, 2], [3.0, inf] ]\n"
                 i (mod i 256) (mod (* i 7) 256) (+ 1000 i) (mod i 10) (if (even? i) "true" "false")
                 (+ 10 (mod i 50)) (mod i 64) (* 128 (mod i 9)) i (mod i 12))))))

(describe "performance"
  (test-timeout 120000 "parse a 1 MB TOML file"
    (let* ([text (big-toml)]
           [path (temp-file "big.toml" text)]
           [doc #f]
           [ms (elapsed-ms (lambda () (set! doc (toml-parse-file path))))])
      (delete-file path)
      (report (format "TOML ~,1f MB" (/ (string-length text) 1e6)) ms)
      (assert-true (>= (string-length text) 1000000))
      (assert-equal 4000 (vector-length (cdr (assoc "server" doc))))
      (assert-true (< ms 30000))))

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
