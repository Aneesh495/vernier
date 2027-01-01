#lang racket/base

;;; tests/unit/test_cli.rkt
;;; Unit test suite for Vernier CLI subcommands and options parser.

(require rackunit
         json
         racket/file
         racket/list
         racket/runtime-path
         racket/system
         racket/port
         racket/string
         "../../vernier/cli/main.rkt")

(test-case "CLI help banner"
  (define out-str
    (with-output-to-string
      (lambda ()
        (with-handlers ([exn:break? void])
          ;; run-cli exits with 0 on empty args
          (run-cli '())))))
  (check-true (string? out-str)))

(test-case "CLI benchmark subcommand execution"
  (define out-str
    (with-output-to-string
      (lambda ()
        (run-cli (list "benchmark" "-n" "100")))))
  (check-true (string? out-str))
  (check-true (string-contains? out-str "Benchmark completed successfully.")))

(test-case "CLI query subcommand execution"
  (define out-str
    (with-output-to-string
      (lambda ()
        (run-cli (list "query" "service = \"web\"")))))
  (check-true (string? out-str))
  (check-true (string-contains? out-str "Query: service = \"web\"")))

(test-case "CLI trace view subcommand execution for missing trace"
  (define err-str
    (with-output-to-string
      (lambda ()
        (run-cli (list "trace" "00000000000000000000000000000000")))))
  (check-true (string? err-str)))

(define-runtime-path cli-script "../../vernier.rkt")
(define (invoke-diff a b)
  (define-values (proc out in err)
    (subprocess #f #f #f (find-executable-path "racket") cli-script "diff" a b))
  (close-output-port in)
  (define stdout (port->string out))
  (define stderr (port->string err))
  (subprocess-wait proc)
  (close-input-port out)
  (close-input-port err)
  (values (subprocess-status proc) stdout stderr))

(test-case "Offline CLI diff emits one JSON report with matched parent context"
  (define dir (make-temporary-file "vernier-diff-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (define a (build-path dir "a.json"))
     (define b (build-path dir "b.json"))
     (define a-id "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
     (define b-id "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
     (define (fixture tid changed?)
       (define (sp id parent name service start end)
         (hash 'trace_id tid 'span_id id 'parent_id parent 'name name 'service_name service
               'kind "internal" 'start_time start 'end_time end
               'attributes (hash 'fixture_secret "not-to-be-copied")))
       (define root (sp "0000000000000001" 'null "root" "web" 0 100))
       (define left (sp "0000000000000002" "0000000000000001" "left" "web" 0 50))
       (define right (sp "0000000000000003" "0000000000000001" "right" "web" 50 100))
       (define q1 (sp "0000000000000004" "0000000000000002" "query" "db" 10 (if changed? 15 10)))
       (define q2 (sp "0000000000000005" "0000000000000003" "query" "db" 60 (if changed? 80 70)))
       (if changed? (list q2 right q1 left root) (list root left q1 right q2)))
     (define (put path data)
       (call-with-output-file path #:exists 'truncate/replace (lambda (out) (write-json data out))))
     (put a (fixture a-id #f))
     (put b (fixture b-id #t))
     (define-values (status stdout stderr) (invoke-diff a b))
     (check-equal? status 0 stderr)
     (check-equal? stderr "")
     (check-false (string-contains? stdout "not-to-be-copied"))
     (define report (call-with-input-string stdout
                      (lambda (port)
                        (define v (read-json port))
                        (check-true (eof-object? (read-json port)))
                        v)))
     (check-equal? (hash-ref report 'baseline_trace_id) a-id)
     (check-equal? (hash-ref report 'candidate_trace_id) b-id)
     (check-equal? (hash-ref report 'total_duration_delta_nanos) 0)
     (check-equal? (hash-ref report 'added) '())
     (check-equal? (hash-ref report 'removed) '())
     (define queries
       (filter (lambda (row) (equal? (hash-ref (hash-ref row 'baseline) 'operation) "query"))
               (hash-ref report 'matched)))
     (check-equal? (map (lambda (row)
                          (map (lambda (step) (hash-ref step 'operation)) (hash-ref row 'context)))
                        queries)
                   '(("root" "left" "query") ("root" "right" "query")))
     (check-equal? (map (lambda (row) (hash-ref row 'delta_nanos)) queries) '(5 10))
     (check-equal? (map (lambda (row) (hash-ref row 'ratio)) queries) '(null 2.0))
     ;; Invalid input produces no partial JSON and a nonzero process status.
     (for ([data (in-list (list '() (hash 'wrong "shape") (list (hash 'wrong "span"))))])
       (put b data)
       (define-values (bad-status bad-out bad-err) (invoke-diff a b))
       (check-equal? bad-status 1)
       (check-equal? bad-out "")
       (check-true (string-contains? bad-err "Error:")))
     (call-with-output-file b #:exists 'truncate/replace
       (lambda (out) (write-json (fixture b-id #t) out) (display " {}" out)))
     (define-values (trailing-status trailing-out trailing-err) (invoke-diff a b))
     (check-equal? trailing-status 1)
     (check-equal? trailing-out "")
     (check-true (string-contains? trailing-err "trailing JSON")))
   (lambda () (delete-directory/files dir))))
