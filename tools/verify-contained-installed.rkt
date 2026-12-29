#lang racket/base

;; Run from an unrelated directory using a copied source-package install.
;; This program uses only synthetic contained intervals and no external I/O.
(require racket/list
         racket/path
         vernier/vernier/core/span
         vernier/vernier/core/trace
         vernier/vernier/dag/critical_path)

(define (expect label actual expected)
  (unless (equal? actual expected)
    (error 'verify-contained-installed "~a: expected ~s, got ~s" label expected actual)))

(define tid "00000000000000000000000000000001")
(define (node id label start end [parent #f])
  (make-span #:trace-id tid #:span-id id #:parent-id parent
             #:name label #:service-name label
             #:start-time start #:end-time end))
(define root (node "0000000000000001" "parent" 100 500))
(define left (node "0000000000000002" "left" 120 200 (span-span-id root)))
(define right (node "0000000000000003" "right" 300 420 (span-span-id root)))
(define (summary result)
  (for/list ([s (in-list (critical-path-result-segments result))])
    (list (critical-segment-service-name s)
          (critical-segment-start-time s)
          (critical-segment-end-time s)
          (critical-segment-segment-type s))))
(define result (analyze-critical-path (make-trace (list root left right))))
(expect 'duration (critical-path-result-critical-duration result) 400)
(expect 'partition (summary result)
        '(("parent" 100 120 compute) ("left" 120 200 compute)
          ("parent" 200 300 wait) ("right" 300 420 compute)
          ("parent" 420 500 compute)))
(expect 'attributions
        (for/list ([a (in-list (critical-path-result-attributions result))])
          (list (service-attribution-service-name a)
                (service-attribution-critical-duration a)))
        '(("left" 80) ("parent" 200) ("right" 120)))
(for ([order (in-list (permutations (list root left right)))])
  (expect 'permutation (analyze-critical-path (make-trace order)) result))
(define tied (node "0000000000000004" "tied" 300 420 (span-span-id root)))
(define tie-result (analyze-critical-path (make-trace (list root left right tied))))
(expect 'tie-branch (map span-span-id (critical-path-result-critical-spans tie-result))
        '("0000000000000001" "0000000000000003"))
(for ([order (in-list (permutations (list root left right tied)))])
  (expect 'tie-permutation (analyze-critical-path (make-trace order)) tie-result))
(define module-path
  (path->complete-path (collection-file-path "critical_path.rkt" "vernier" "vernier" "dag")))
(displayln (path->string module-path))
(displayln "Installed contained partition: exact duration, gap, attribution and 30 permutations.")
