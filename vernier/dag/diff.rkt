#lang racket/base

;;; vernier/dag/diff.rkt
;;; Structural trace comparison and latency regression differencing.
;;; Detects operational regressions, unexpected branch divergence, and retry loops.

(require racket/contract
         racket/list
         racket/set
         racket/math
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
  [diff-traces (-> trace-record? trace-record? trace-diff-result?)]
  [diff-traces/report (-> trace-record? trace-record? hash?)]))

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
(define (compare-traces tr-a tr-b on-match)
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

  (define (compare-siblings a b parent-path)
    (define map-a (group-siblings a))
    (define map-b (group-siblings b))
    (define signatures (sort (set->list (set-union (list->set (hash-keys map-a))
                                                  (list->set (hash-keys map-b))))
                             signature<?))
    (for ([sig (in-list signatures)])
      (let loop ([as (sort (hash-ref map-a sig '()) span-order<?)]
                 [bs (sort (hash-ref map-b sig '()) span-order<?)]
                 [ordinal 0])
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
           (define difference
             (span-diff (span-name sa) (span-service-name sa) da db (- db da)
                        (and (not (zero? da)) (/ db (* 1.0 da))) stat-diff))
           (define context
             (cons (hash 'service (span-service-name sa)
                         'operation (span-name sa)
                         'kind (symbol->string (span-kind sa))
                         'ordinal ordinal)
                   parent-path))
           (set! matched (cons difference matched))
           (on-match sa sb difference context)
           (compare-siblings (children g-a sa) (children g-b sb) context)
           (loop (cdr as) (cdr bs) (add1 ordinal))]))))

  ;; A missing parent is not a root with known context. Keep the entire
  ;; orphan subtree unmatched; do not manufacture correspondence.
  (define-values (explicit-a orphan-a) (partition span-root? (roots g-a)))
  (define-values (explicit-b orphan-b) (partition span-root? (roots g-b)))
  (compare-siblings explicit-a explicit-b '())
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

;; Keep the compact legacy result allocation independent of serialized paths.
(define (diff-traces tr-a tr-b)
  (compare-traces tr-a tr-b (lambda (a b difference path) (void))))

(define (span-reference s)
  (hash 'span_id (span-span-id s)
        'parent_id (or (span-parent-id s) 'null)
        'service (span-service-name s)
        'operation (span-name s)
        'kind (symbol->string (span-kind s))
        'start_nanos (span-start-time s)
        'end_nanos (span-end-time s)
        'status (symbol->string (span-status-code s))))

;; JSON-compatible report for local inspection. Context ordinals are zero-
;; based per identical sibling key; no attributes, events or links are copied.
(define (diff-traces/report tr-a tr-b)
  (define matches '())
  (define context-items 0)
  (define context-chars 0)
  (define result
    (compare-traces
     tr-a tr-b
     (lambda (a b difference path)
       ;; A deeply nested report repeats ancestors; bound expansion before
       ;; materializing paths so an input-sized tree cannot allocate n² JSON.
       (set! context-items (+ context-items (length path)))
       (set! context-chars
             (+ context-chars
                (for/sum ([step (in-list path)])
                  (+ (string-length (hash-ref step 'service))
                     (string-length (hash-ref step 'operation))
                     (string-length (hash-ref step 'kind))))))
       (when (or (> context-items 100000) (> context-chars 1000000))
         (error 'diff-traces/report "context expansion exceeds report limit"))
       (set! matches
             (cons (hash 'context (reverse path)
                         'baseline (span-reference a)
                         'candidate (span-reference b)
                         'duration_a_nanos (span-diff-duration-a difference)
                         'duration_b_nanos (span-diff-duration-b difference)
                         'delta_nanos (span-diff-duration-delta difference)
                         'ratio (if (zero? (span-diff-duration-a difference))
                                    'null
                                    (let ([r (span-diff-ratio difference)])
                                      (if (and (real? r) (not (infinite? r)) (not (nan? r))) r 'null))))
                   matches)))))
  (hash 'baseline_trace_id (trace-diff-result-trace-id-a result)
        'candidate_trace_id (trace-diff-result-trace-id-b result)
        'total_duration_delta_nanos (trace-diff-result-total-duration-delta result)
        'matched (reverse matches)
        'added (map span-reference (trace-diff-result-added-in-b result))
        'removed (map span-reference (trace-diff-result-removed-in-b result))))
