#lang racket/base

;;; vernier/dag/critical_path.rkt
;;; Deterministic interval ownership and selected branch accounting.
;;; The contained synthetic tree contract is described in docs/critical-path.md.

(require racket/contract
         racket/list
         racket/set
         racket/match
         "../core/time.rkt"
         "../core/span.rkt"
         "../core/trace.rkt"
         "graph.rkt")

(provide
 (contract-out
  ;; Critical path segment
  [struct critical-segment ([span-id string?]
                            [service-name string?]
                            [name string?]
                            [start-time exact-integer?]
                            [end-time exact-integer?]
                            [duration exact-integer?]
                            [segment-type (or/c 'compute 'wait)])]
  
  ;; Service bottleneck attribution
  [struct service-attribution ([service-name string?]
                               [critical-duration exact-integer?]
                               [percentage real?])]
  
  ;; Full critical path result
  [struct critical-path-result ([trace-id string?]
                                [critical-spans (listof span?)]
                                [critical-duration exact-integer?]
                                [total-trace-duration exact-integer?]
                                [segments (listof critical-segment?)]
                                [attributions (listof service-attribution?)])]
  
  ;; Main analysis entrypoint
  [analyze-critical-path (-> trace-record? critical-path-result?)]))

(struct critical-segment (span-id service-name name start-time end-time duration segment-type)
  #:transparent)

(struct service-attribution (service-name critical-duration percentage)
  #:transparent)

(struct critical-path-result (trace-id
                              critical-spans
                              critical-duration
                              total-trace-duration
                              segments
                              attributions)
  #:transparent)

;; Stable order for the declared synthetic contained-tree model.
(define (span-start-before? a b)
  (or (< (span-start-time a) (span-start-time b))
      (and (= (span-start-time a) (span-start-time b))
           (string<? (span-span-id a) (span-span-id b)))))

;; Latest finish wins; for equal finish choose earlier start, then lexical ID.
;; This is a stable display/ownership convention, not a causal inference.
(define (span-finish-before? a b)
  (or (> (span-end-time a) (span-end-time b))
      (and (= (span-end-time a) (span-end-time b))
           (span-start-before? a b))))

;; Analyzes the causal execution graph and determines the critical path
(define (analyze-critical-path tr)
  (define g (trace->dag tr))
  (define tid (trace-record-trace-id tr))
  (define root (trace-record-root-span tr))
  (define total-dur (max 1 (trace-record-duration tr)))
  
  (if (not root)
      (critical-path-result tid '() 0 total-dur '() '())
      (let* ([critical-sid-set (compute-critical-span-ids g root)]
             [critical-span-list
              (sort (filter (lambda (s) (set-member? critical-sid-set (span-span-id s)))
                            (trace-record-spans tr))
                    span-start-before?)]
             [segments (disjoint-critical-segments (decompose-critical-segments g root)
                                                   critical-sid-set)]
             [crit-dur (for/sum ([seg (in-list segments)]) (critical-segment-duration seg))]
             [attributions (compute-service-attributions segments total-dur)])
        (critical-path-result tid
                              critical-span-list
                              crit-dur
                              total-dur
                              segments
                              attributions))))

;; Computes the set of span IDs lying on the critical path recursively
(define (compute-critical-span-ids g root-span)
  (define critical-set (mutable-set))
  (set-add! critical-set (span-span-id root-span))
  
  (let walk ([curr-sid (span-span-id root-span)])
    (define children-ids (hash-ref (trace-dag-adj-out g) curr-sid '()))
    (unless (null? children-ids)
      ;; Find child with maximum impact / latest finish time
      (define children-spans
        (map (lambda (cid) (hash-ref (trace-dag-nodes g) cid)) children-ids))
      ;; Select the child that determined the parent's completion
      (define bottleneck-child
        (for/fold ([best (first children-spans)])
                  ([candidate (in-list (cdr children-spans))])
          (if (span-finish-before? candidate best) candidate best)))
      (set-add! critical-set (span-span-id bottleneck-child))
      (walk (span-span-id bottleneck-child))))
  
  critical-set)

;; Decomposes the critical path into contiguous non-overlapping segments
;; distinguishing between local compute time and downstream wait time.
(define (decompose-critical-segments g root-span)
  (define (process-span s accumulated)
    (define sid (span-span-id s))
    (define svc (span-service-name s))
    (define name (span-name s))
    (define s-start (span-start-time s))
    (define s-end (span-end-time s))
    
    (define child-ids (hash-ref (trace-dag-adj-out g) sid '()))
    (if (null? child-ids)
        ;; Leaf span: entirely compute
        (cons (critical-segment sid svc name s-start s-end (- s-end s-start) 'compute)
              accumulated)
        (let* ([children (sort (map (lambda (cid) (hash-ref (trace-dag-nodes g) cid)) child-ids)
                               span-start-before?)]
               [child-segments
                ;; Thread a shared immutable list through the walk. Appending
                ;; every descendant list at each ancestor is quadratic on
                ;; a deep contained chain. The final partition sorts output.
                (for/fold ([acc accumulated]) ([child (in-list children)])
                  (process-span child acc))]
               ;; Time before first child started is parent's local compute
               [first-child (first children)]
               [prefix-dur (- (span-start-time first-child) s-start)]
               [prefix-seg
                (if (> prefix-dur 0)
                    (list (critical-segment sid svc (string-append name " [pre-dispatch]")
                                           s-start (span-start-time first-child) prefix-dur 'compute))
                    '())]
               ;; The complement between contained children is wall-clock
               ;; time with no child attribution. Do not infer CPU activity
               ;; or repair clock skew from these missing observations.
               [interior-gaps
                (if (andmap (lambda (c)
                              (and (<= s-start (span-start-time c))
                                   (<= (span-end-time c) s-end)))
                            children)
                    (let-values ([(gaps ignored)
                                  (for/fold ([gaps '()] [covered-end (span-end-time first-child)])
                                            ([c (in-list (cdr children))])
                                    (define next-start (span-start-time c))
                                    (values
                                     (if (< covered-end next-start)
                                         (cons (critical-segment
                                                sid svc (string-append name " [unattributed gap]")
                                                covered-end next-start
                                                (- next-start covered-end) 'wait)
                                               gaps)
                                         gaps)
                                     (max covered-end (span-end-time c))))])
                      (reverse gaps))
                    '())]
               ;; Time after last child finished is parent's post-processing compute
               [last-finish (apply max (map span-end-time children))]
               [suffix-dur (- s-end last-finish)]
               [suffix-seg
                (if (> suffix-dur 0)
                    (list (critical-segment sid svc (string-append name " [post-process]")
                                           last-finish s-end suffix-dur 'compute))
                    '())])
          (append prefix-seg interior-gaps suffix-seg child-segments))))
  
  (define raw-segments (process-span root-span '()))
  ;; Ignore zero-length intervals before resolving overlaps.
  (filter (lambda (seg) (> (critical-segment-duration seg) 0)) raw-segments))

;; Keep the union of observed wall-clock intervals, not the sum of overlapping
;; children. The selected critical branch owns shared time; an earlier segment
;; wins overlaps within either priority tier. These intervals are half-open.
(define (disjoint-critical-segments segments critical-ids)
  (define (clip seg start end)
    (struct-copy critical-segment seg
                 [start-time start] [end-time end] [duration (- end start)]))

  (define (start-before? a b)
    (define a-start (critical-segment-start-time a))
    (define b-start (critical-segment-start-time b))
    (or (< a-start b-start)
        (and (= a-start b-start)
             (string<? (critical-segment-span-id a) (critical-segment-span-id b)))))

  (define (own-time spans)
    (let loop ([remaining (sort spans start-before?)] [end #f] [out '()])
      (cond
        [(null? remaining) (reverse out)]
        [else
         (define seg (car remaining))
         (define start (critical-segment-start-time seg))
         (define stop (critical-segment-end-time seg))
         (define next-start (if end (max end start) start))
         (if (< next-start stop)
             (loop (cdr remaining) stop (cons (clip seg next-start stop) out))
             (loop (cdr remaining) end out))])))

  (define-values (critical other)
    (partition (lambda (seg) (set-member? critical-ids (critical-segment-span-id seg)))
               segments))
  (define primary (own-time critical))
  (define secondary (own-time other))

  ;; Subtract sorted, disjoint primary intervals in a single pass. Keep both
  ;; sides if a primary interval splits a secondary one.
  (define exclusive-secondary
    (let loop ([rest secondary] [higher primary] [out '()])
      (cond
        [(null? rest) out]
        [(null? higher) (append rest out)]
        [else
         (define low (car rest))
         (define high (car higher))
         (define start (critical-segment-start-time low))
         (define stop (critical-segment-end-time low))
         (define high-start (critical-segment-start-time high))
         (define high-stop (critical-segment-end-time high))
         (cond
           [(<= high-stop start) (loop rest (cdr higher) out)]
           [(<= stop high-start) (loop (cdr rest) higher (cons low out))]
           [else
            (define next-out (if (< start high-start)
                                 (cons (clip low start high-start) out)
                                 out))
            (if (< high-stop stop)
                (loop (cons (clip low high-stop stop) (cdr rest)) (cdr higher) next-out)
                (loop (cdr rest) higher next-out))])])))
  (sort (append primary exclusive-secondary) start-before?))

;; Computes percentage of critical path attributable to each service
(define (compute-service-attributions segments total-duration)
  (define service-totals (make-hash))
  (for ([seg (in-list segments)])
    (hash-update! service-totals
                  (critical-segment-service-name seg)
                  (lambda (acc) (+ acc (critical-segment-duration seg)))
                  0))
  
  (for/list ([svc (in-list (sort (hash-keys service-totals) string<?))])
    (define dur (hash-ref service-totals svc))
    (define pct (* (/ dur (max 1 total-duration)) 100.0))
    (service-attribution svc dur (round-to-2-decimals pct))))

(define (round-to-2-decimals n)
  (/ (round (* n 100.0)) 100.0))
