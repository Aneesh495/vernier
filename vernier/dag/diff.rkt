#lang racket/base

;;; vernier/dag/diff.rkt
;;; Structural trace comparison and latency regression differencing.
;;; Detects operational regressions, unexpected branch divergence, and retry loops.

(require racket/contract
         racket/list
         racket/set
         "../core/span.rkt"
         "../core/trace.rkt"
         "graph.rkt")

(provide
 (contract-out
  ;; Diff records
  [struct span-diff ([operation string?]
                     [service string?]
                     [duration-a (or/c exact-integer? #f)]
                     [duration-b (or/c exact-integer? #f)]
                     [duration-delta (or/c exact-integer? #f)]
                     [ratio (or/c real? #f)]
                     [status-diff (or/c (cons/c symbol? symbol?) #f)])]
  
  [struct trace-diff-result ([trace-id-a string?]
                             [trace-id-b string?]
                             [matched-spans (listof span-diff?)]
                             [added-in-b (listof span?)]
                             [removed-in-b (listof span?)]
                             [total-duration-delta exact-integer?]
                             [divergence-summary string?])]
  
  ;; Comparison entrypoint
  [diff-traces (-> trace-record? trace-record? trace-diff-result?)]))

(struct span-diff (operation
                   service
                   duration-a
                   duration-b
                   duration-delta
                   ratio
                   status-diff)
  #:transparent)

(struct trace-diff-result (trace-id-a
                           trace-id-b
                           matched-spans
                           added-in-b
                           removed-in-b
                           total-duration-delta
                           divergence-summary)
  #:transparent)

;; An operation signature is a tuple, not string concatenation; different
;; span kinds are not interchangeable. Siblings of one matched parent
;; are paired in chronological order, with ID only as a deterministic tie.
(define (span-signature s)
  (list (span-service-name s) (span-name s) (symbol->string (span-kind s))))

(define (signature<? a b)
  (cond [(null? a) (not (null? b))]
        [(string<? (car a) (car b)) #t]
        [(string<? (car b) (car a)) #f]
        [else (signature<? (cdr a) (cdr b))]))

(define (span-order<? a b)
  (cond [(< (span-start-time a) (span-start-time b)) #t]
        [(> (span-start-time a) (span-start-time b)) #f]
        [(< (span-end-time a) (span-end-time b)) #t]
        [(> (span-end-time a) (span-end-time b)) #f]
        [else (string<? (span-span-id a) (span-span-id b))]))

(define (group-siblings spans)
  (define groups (make-hash))
  (for ([s (in-list spans)])
    (hash-update! groups (span-signature s) (lambda (lst) (cons s lst)) '()))
  groups)

(define (children g s)
  (map (lambda (id) (hash-ref (trace-dag-nodes g) id))
       (hash-ref (trace-dag-adj-out g) (span-span-id s) '())))

(define (roots g)
  (map (lambda (id) (hash-ref (trace-dag-nodes g) id)) (trace-dag-roots g)))

;; Visit a forest in stable preorder using a worklist.  Every known-parent
;; edge of a valid trace has exactly one owner. Duplicate IDs and cyclic
;; components have no unambiguous parent context; reject them before diffing.
(define (forest-spans g initial)
  (let loop ([pending (sort initial span-order<?)] [out '()])
    (if (null? pending)
        (reverse out)
        (let ([s (car pending)])
          (loop (append (sort (children g s) span-order<?) (cdr pending))
                (cons s out))))))

(define (validated-graph tr)
  (define g (trace->dag tr))
  (unless (= (length (trace-record-spans tr)) (hash-count (trace-dag-nodes g)))
    (error 'diff-traces "duplicate span IDs prevent unambiguous structural matching"))
  (unless (= (length (forest-spans g (roots g))) (hash-count (trace-dag-nodes g)))
    (error 'diff-traces "cyclic parent relationships prevent structural matching"))
  g)

;; Compare only groups under paired parents. An unmatched parent owns an
;; entirely unmatched subtree, rather than allowing its child to be compared
;; with an unrelated operation elsewhere in the trace.
(define (diff-traces tr-a tr-b)
  (define id-a (trace-record-trace-id tr-a))
  (define id-b (trace-record-trace-id tr-b))
  (define g-a (validated-graph tr-a))
  (define g-b (validated-graph tr-b))
  (define matched '())
  (define added '())
  (define removed '())

  (define (record-unmatched! a b)
    (for ([s (in-list (forest-spans g-a a))])
      (set! removed (cons s removed)))
    (for ([s (in-list (forest-spans g-b b))])
      (set! added (cons s added))))

  (define (compare-siblings a b)
    (define map-a (group-siblings a))
    (define map-b (group-siblings b))
    (define signatures (sort (set->list (set-union (list->set (hash-keys map-a))
                                                  (list->set (hash-keys map-b))))
                             signature<?))
    (for ([sig (in-list signatures)])
      (let loop ([as (sort (hash-ref map-a sig '()) span-order<?)]
                 [bs (sort (hash-ref map-b sig '()) span-order<?)])
        (cond
          [(or (null? as) (null? bs)) (record-unmatched! as bs)]
          [else
           (define sa (car as))
           (define sb (car bs))
           (define da (span-duration sa))
           (define db (span-duration sb))
           (define stat-diff
             (if (eq? (span-status-code sa) (span-status-code sb))
                 #f
                 (cons (span-status-code sa) (span-status-code sb))))
           (set! matched
                 (cons (span-diff (span-name sa) (span-service-name sa) da db (- db da)
                                  (and (not (zero? da)) (/ db (* 1.0 da))) stat-diff)
                       matched))
           (compare-siblings (children g-a sa) (children g-b sb))
           (loop (cdr as) (cdr bs))]))))

  ;; A missing parent is not a root with known context. Keep the entire
  ;; orphan subtree unmatched; do not manufacture correspondence.
  (define-values (explicit-a orphan-a) (partition span-root? (roots g-a)))
  (define-values (explicit-b orphan-b) (partition span-root? (roots g-b)))
  (compare-siblings explicit-a explicit-b)
  (record-unmatched! orphan-a orphan-b)

  (define dur-delta (- (trace-record-duration tr-b) (trace-record-duration tr-a)))
  (define summary
    (format "Total duration delta: ~ams (~a% change). Matched: ~a, Added: ~a, Removed: ~a"
            (quotient dur-delta 1000000)
            (round (* 100.0 (/ dur-delta (max 1 (trace-record-duration tr-a)))))
            (length matched)
            (length added)
            (length removed)))
  
  (trace-diff-result id-a id-b (reverse matched) (reverse added) (reverse removed) dur-delta summary))
