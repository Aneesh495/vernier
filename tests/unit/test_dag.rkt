#lang racket/base

;;; tests/unit/test_dag.rkt
;;; Unit test suite for DAG construction, cycle breaking, clock skew,
;;; critical path analysis, and structural trace differencing.

(require rackunit
         racket/list
         racket/set
         "../../vernier/core/id.rkt"
         "../../vernier/core/span.rkt"
         "../../vernier/core/trace.rkt"
         "../../vernier/dag/graph.rkt"
         "../../vernier/dag/cycle.rkt"
         "../../vernier/dag/clock_skew.rkt"
         "../../vernier/dag/critical_path.rkt"
         "../../vernier/dag/diff.rkt")

(test-case "DAG construction and topological sorting"
  (define tid (make-trace-id))
  (define s1 (make-span #:trace-id tid #:span-id "0000000000000001" #:name "Root"
                        #:service-name "A" #:start-time 100 #:end-time 500))
  (define s2 (make-span #:trace-id tid #:span-id "0000000000000002" #:parent-id "0000000000000001"
                        #:name "Child1" #:service-name "B" #:start-time 150 #:end-time 300))
  (define s3 (make-span #:trace-id tid #:span-id "0000000000000003" #:parent-id "0000000000000001"
                        #:name "Child2" #:service-name "C" #:start-time 310 #:end-time 450))
  
  (define tr (make-trace (list s1 s2 s3)))
  (define g (trace->dag tr))
  (check-equal? (length (trace-dag-roots g)) 1)
  (check-equal? (car (trace-dag-roots g)) "0000000000000001")
  (check-equal? (length (trace-dag-leaves g)) 2)
  (check-equal? (dag-depth g "0000000000000001") 0)
  (check-equal? (dag-depth g "0000000000000002") 1)
  (check-equal? (dag-max-depth g) 1)
  
  (define topo (dag-topological-sort g))
  (check-not-false topo)
  (check-equal? (car topo) "0000000000000001")
  (check-false (dag-cyclic? g)))

(test-case "Cycle detection and cycle breaker"
  ;; Create a cycle: 1 -> 2 -> 3 -> 1
  (define tid (make-trace-id))
  (define s1 (make-span #:trace-id tid #:span-id "0000000000000001" #:parent-id "0000000000000003"
                        #:name "A" #:service-name "svc" #:start-time 100 #:end-time 200))
  (define s2 (make-span #:trace-id tid #:span-id "0000000000000002" #:parent-id "0000000000000001"
                        #:name "B" #:service-name "svc" #:start-time 200 #:end-time 300))
  (define s3 (make-span #:trace-id tid #:span-id "0000000000000003" #:parent-id "0000000000000002"
                        #:name "C" #:service-name "svc" #:start-time 300 #:end-time 400))
  
  (define tr (make-trace (list s1 s2 s3)))
  (define g (trace->dag tr))
  (check-true (dag-cyclic? g))
  (check-false (dag-topological-sort g))
  
  (define break-res (dag-break-cycles g))
  (check-false (dag-cyclic? (cycle-break-result-sanitized-dag break-res)))
  (check-true (> (length (cycle-break-result-broken-edges break-res)) 0)))

(test-case "Clock skew estimation and compensation"
  (define tid (make-trace-id))
  ;; Client on Service A: [1000, 2000]
  ;; Server on Service B with +500ns clock offset: [1600, 2400]
  (define s-client (make-span #:trace-id tid #:span-id "0000000000000001" #:name "call"
                              #:service-name "frontend" #:start-time 1000 #:end-time 2000))
  (define s-server (make-span #:trace-id tid #:span-id "0000000000000002" #:parent-id "0000000000000001"
                              #:name "handle" #:service-name "backend" #:start-time 1600 #:end-time 2400))
  
  (define tr-skewed (make-trace (list s-client s-server)))
  (define g-skewed (trace->dag tr-skewed))
  (define skew-estimates (estimate-clock-skew g-skewed))
  (check-equal? (length skew-estimates) 1)
  (define est (car skew-estimates))
  (check-equal? (service-skew-offset-service-a est) "frontend")
  (check-equal? (service-skew-offset-service-b est) "backend")
  (check-true (> (service-skew-offset-offset-nanos est) 0))
  
  ;; Apply compensation
  (define tr-fixed (compensate-trace-skew tr-skewed))
  (check-not-false tr-fixed))

(test-case "Critical path analysis with concurrent asynchronous branches"
  ;; Root span runs from 1000 to 2000 (total duration 1000).
  ;; It launches two parallel RPCs:
  ;; Child 1 (fast): 1100 to 1300 (duration 200)
  ;; Child 2 (slow, bottleneck): 1100 to 1900 (duration 800)
  (define tid (make-trace-id))
  (define root-s (make-span #:trace-id tid #:span-id "0000000000000001" #:name "RootReq"
                            #:service-name "gateway" #:start-time 1000 #:end-time 2000))
  (define child-fast (make-span #:trace-id tid #:span-id "0000000000000002" #:parent-id "0000000000000001"
                                #:name "FastCache" #:service-name "redis" #:start-time 1100 #:end-time 1300))
  (define child-slow (make-span #:trace-id tid #:span-id "0000000000000003" #:parent-id "0000000000000001"
                                #:name "SlowDB" #:service-name "postgres" #:start-time 1100 #:end-time 1900))
  
  (define tr (make-trace (list root-s child-fast child-slow)))
  (define cp-res (analyze-critical-path tr))
  (check-equal? (critical-path-result-trace-id cp-res) tid)
  (check-equal? (critical-path-result-total-trace-duration cp-res) 1000)
  
  ;; The critical spans must contain the Root and Child 2 (SlowDB), NOT Child 1
  (define crit-ids (map span-span-id (critical-path-result-critical-spans cp-res)))
  (check-not-false (member "0000000000000001" crit-ids) "Root must be on critical path")
  (check-not-false (member "0000000000000003" crit-ids) "SlowDB must be on critical path")
  (check-false (member "0000000000000002" crit-ids) "FastCache must not be on critical path")
  
  ;; Parallel time is wall time once, assigned to the critical branch.
  (check-equal? (critical-path-result-critical-duration cp-res) 1000)
  (check-equal? (map critical-segment-service-name
                     (critical-path-result-segments cp-res))
                '("gateway" "postgres" "gateway"))

  ;; Verify service attributions: postgres should dominate
  (define attrs (critical-path-result-attributions cp-res))
  (define pg-attr (findf (lambda (a) (string=? (service-attribution-service-name a) "postgres")) attrs))
  (check-not-false pg-attr)
  (check-true (> (service-attribution-percentage pg-attr) 50.0)))

(test-case "Partially overlapping siblings retain exclusive time"
  (define tid (make-trace-id))
  (define root (make-span #:trace-id tid #:span-id "0000000000000001"
                          #:name "Root" #:service-name "gateway"
                          #:start-time 100 #:end-time 500))
  (define early (make-span #:trace-id tid #:span-id "0000000000000002"
                           #:parent-id "0000000000000001"
                           #:name "Early" #:service-name "cache"
                           #:start-time 120 #:end-time 250))
  (define late (make-span #:trace-id tid #:span-id "0000000000000003"
                          #:parent-id "0000000000000001"
                          #:name "Late" #:service-name "db"
                          #:start-time 200 #:end-time 420))
  (define result (analyze-critical-path (make-trace (list root early late))))
  (define (bounds seg)
    (list (critical-segment-service-name seg)
          (critical-segment-start-time seg)
          (critical-segment-end-time seg)))
  (check-equal? (map bounds (critical-path-result-segments result))
                '(("gateway" 100 120) ("cache" 120 200)
                  ("db" 200 420) ("gateway" 420 500)))
  (check-equal? (critical-path-result-critical-duration result) 400))

(test-case "Structural trace diffing"
  (define tid-a (make-trace-id))
  (define tid-b (make-trace-id))
  
  (define s1-a (make-span #:trace-id tid-a #:span-id "0000000000000001" #:name "API" #:service-name "web"
                          #:start-time 100 #:end-time 200))
  (define s2-a (make-span #:trace-id tid-a #:span-id "0000000000000002" #:parent-id "0000000000000001"
                          #:name "Query" #:service-name "db" #:start-time 120 #:end-time 180))
  
  (define s1-b (make-span #:trace-id tid-b #:span-id "0000000000000001" #:name "API" #:service-name "web"
                          #:start-time 100 #:end-time 350))
  (define s2-b (make-span #:trace-id tid-b #:span-id "0000000000000002" #:parent-id "0000000000000001"
                          #:name "Query" #:service-name "db" #:start-time 120 #:end-time 280))
  (define s3-b (make-span #:trace-id tid-b #:span-id "0000000000000003" #:parent-id "0000000000000001"
                          #:name "Retry" #:service-name "db" #:start-time 290 #:end-time 340))
  
  (define tr-a (make-trace (list s1-a s2-a)))
  (define tr-b (make-trace (list s1-b s2-b s3-b)))
  
  (define d (diff-traces tr-a tr-b))
  (check-equal? (trace-diff-result-trace-id-a d) tid-a)
  (check-equal? (trace-diff-result-trace-id-b d) tid-b)
  (check-equal? (length (trace-diff-result-matched-spans d)) 2)
  (check-equal? (length (trace-diff-result-added-in-b d)) 1)
  (check-equal? (length (trace-diff-result-removed-in-b d)) 0)
  (check-true (> (trace-diff-result-total-duration-delta d) 0)))

(test-case "Contained disjoint siblings conserve parent wall time including the unobserved gap"
  (define tid (make-trace-id))
  (define root (make-span #:trace-id tid #:span-id "0000000000000001"
                         #:name "Parent" #:service-name "parent"
                         #:start-time 100 #:end-time 500))
  (define early (make-span #:trace-id tid #:span-id "0000000000000002"
                          #:parent-id "0000000000000001"
                          #:name "Early" #:service-name "left"
                          #:start-time 120 #:end-time 200))
  (define late (make-span #:trace-id tid #:span-id "0000000000000003"
                         #:parent-id "0000000000000001"
                         #:name "Late" #:service-name "right"
                         #:start-time 300 #:end-time 420))
  (define cp (analyze-critical-path (make-trace (list root early late))))
  (check-equal? (critical-path-result-critical-duration cp) 400)
  (define (shape seg)
    (list (critical-segment-service-name seg)
          (critical-segment-start-time seg)
          (critical-segment-end-time seg)
          (critical-segment-segment-type seg)))
  (check-equal? (map shape (critical-path-result-segments cp))
                '(("parent" 100 120 compute) ("left" 120 200 compute)
                  ("parent" 200 300 wait) ("right" 300 420 compute)
                  ("parent" 420 500 compute)))
  (check-equal? (for/sum ([a (in-list (critical-path-result-attributions cp))])
                  (service-attribution-critical-duration a))
                400))

(test-case "Contained interval partition matches every two-child unit-cell oracle"
  ;; Synthetic integer grid only. Each nonempty interval is half open.
  (define tid (make-trace-id))
  (define root (make-span #:trace-id tid #:span-id "0000000000000001"
                         #:name "Parent" #:service-name "parent"
                         #:start-time 0 #:end-time 8))
  (define intervals
    (for*/list ([start (in-range 8)] [end (in-range (+ start 1) 9)])
      (cons start end)))
  (define (child id name interval)
    (make-span #:trace-id tid #:span-id id
               #:parent-id "0000000000000001"
               #:name name #:service-name name
               #:start-time (car interval) #:end-time (cdr interval)))
  (define (covers? interval cell)
    (<= (car interval) cell (- (cdr interval) 1)))
  (for* ([a (in-list intervals)] [b (in-list intervals)])
    (define cp
      (analyze-critical-path
       (make-trace (list root (child "0000000000000002" "left" a)
                         (child "0000000000000003" "right" b)))))
    (define segments (critical-path-result-segments cp))
    (check-equal? (critical-path-result-critical-duration cp) 8)
    (for ([cell (in-range 8)])
      (define owning
        (filter (lambda (s)
                  (<= (critical-segment-start-time s) cell
                      (- (critical-segment-end-time s) 1)))
                segments))
      (check-equal? (length owning) 1)
      (define uncovered-interior?
        (and (<= (min (car a) (car b)) cell)
             (< cell (max (cdr a) (cdr b)))
             (not (covers? a cell)) (not (covers? b cell))))
      (check-equal? (eq? (critical-segment-segment-type (car owning)) 'wait)
                    uncovered-interior?)))
  (displayln "Contained interval oracle: 1296 ordered pairs, 10368 unit cells."))

(test-case "Equal-finish ties and output ordering are independent of synthetic input order"
  (define tid (make-trace-id))
  (define root (make-span #:trace-id tid #:span-id "0000000000000001"
                         #:name "Root" #:service-name "root"
                         #:start-time 0 #:end-time 10))
  (define (child id name start end parent)
    (make-span #:trace-id tid #:span-id id #:parent-id parent
               #:name name #:service-name name #:start-time start #:end-time end))
  ;; A and B have identical times; C starts later, all finish at 8.
  ;; The branch choice is a reproducible tie-break, not causal proof.
  (define a (child "0000000000000002" "a" 2 8 "0000000000000001"))
  (define b (child "0000000000000003" "b" 2 8 "0000000000000001"))
  (define c (child "0000000000000004" "c" 3 8 "0000000000000001"))
  (define nested (child "0000000000000005" "nested" 2 6 "0000000000000002"))
  (define expected (analyze-critical-path (make-trace (list root a b c nested))))
  (check-equal? (map span-span-id (critical-path-result-critical-spans expected))
                '("0000000000000001" "0000000000000002" "0000000000000005"))
  (check-equal? (critical-path-result-critical-duration expected) 10)
  (check-equal? (map service-attribution-service-name
                     (critical-path-result-attributions expected))
                '("a" "nested" "root"))
  (for ([order (in-list (permutations (list root a b c nested)))])
    (check-equal? (analyze-critical-path (make-trace order)) expected))
  (displayln "Contained tie oracle: 120 permutations produce the identical result."))

(test-case "Deep contained chain retains exact interval partition and attribution"
  (define tid (make-trace-id))
  (define depth 400)
  (define (sid i) (number->string (+ 1000000000000000 i)))
  (define (svc i) (format "level-~a" i))
  (define spans
    (for/list ([i (in-range depth)])
      (make-span #:trace-id tid #:span-id (sid i)
                 #:parent-id (and (> i 0) (sid (- i 1)))
                 #:name (svc i) #:service-name (svc i)
                 #:start-time i #:end-time (- (* 2 depth) i))))
  (define cp (analyze-critical-path (make-trace (reverse spans))))
  (define segments (critical-path-result-segments cp))
  (check-equal? (critical-path-result-critical-duration cp) (* 2 depth))
  (check-equal? (length segments) (- (* 2 depth) 1))
  (check-equal? (map span-span-id (critical-path-result-critical-spans cp))
                (map sid (range depth)))
  ;; Each level has one unit at each end, except the leaf whose two
  ;; units are contiguous. Compare every cell to that independent formula.
  (for ([cell (in-range (* 2 depth))])
    (define owner (min cell (- (* 2 depth) 1 cell)))
    (define found
      (findf (lambda (seg)
               (<= (critical-segment-start-time seg) cell
                   (- (critical-segment-end-time seg) 1)))
             segments))
    (check-not-false found)
    (check-equal? (critical-segment-span-id found) (sid owner))
    (check-equal? (critical-segment-segment-type found) 'compute))
  (check-equal? (length (critical-path-result-attributions cp)) depth)
  (for ([attr (in-list (critical-path-result-attributions cp))])
    (check-equal? (service-attribution-critical-duration attr) 2))
  (displayln "Contained chain oracle: 400 levels, 799 disjoint segments, 800 cells."))

(test-case "Trace diff matches identical operations inside their own parent contexts"
  (define (fixture tid flip? changed?)
    (define (mk id name svc start end [parent #f])
      (make-span #:trace-id tid #:span-id id #:name name #:service-name svc
                 #:start-time start #:end-time end #:parent-id parent))
    (define root (mk "0000000000000001" "root" "web" 0 300))
    (define a (mk "0000000000000002" "alpha" "web" 0 150 "0000000000000001"))
    (define b (mk "0000000000000003" "beta" "web" 150 300 "0000000000000001"))
    (define ac (mk "0000000000000004" "query" "db" 10 (if changed? 30 20) "0000000000000002"))
    (define bc (mk "0000000000000005" "query" "db" 160 260 "0000000000000003"))
    (if flip? (list bc b ac a root) (list root a ac b bc)))
  (define xs (fixture (make-trace-id) #f #f))
  (define ys (fixture (make-trace-id) #t #t))
  (define (pairs d)
    (sort (for/list ([s (in-list (trace-diff-result-matched-spans d))]
                     #:when (string=? (span-diff-operation s) "query"))
            (list (span-diff-duration-a s) (span-diff-duration-b s)))
          < #:key car))
  (define expected (diff-traces (make-trace xs) (make-trace ys)))
  (check-equal? (pairs expected) '((10 20) (100 100)))
  (for ([order (in-list (permutations ys))])
    (check-equal? (diff-traces (make-trace xs) (make-trace order)) expected)))

(test-case "Trace diff does not match children across unmatched parents"
  (define (fixture parent-name tid)
    (list (make-span #:trace-id tid #:span-id "0000000000000001" #:name "root"
                     #:service-name "web" #:start-time 0 #:end-time 100)
          (make-span #:trace-id tid #:span-id "0000000000000002" #:parent-id "0000000000000001"
                     #:name parent-name #:service-name "web" #:start-time 10 #:end-time 90)
          (make-span #:trace-id tid #:span-id "0000000000000003" #:parent-id "0000000000000002"
                     #:name "query" #:service-name "db" #:start-time 20 #:end-time 80)))
  (define d (diff-traces (make-trace (fixture "old" (make-trace-id)))
                         (make-trace (fixture "new" (make-trace-id)))))
  (check-equal? (map span-diff-operation (trace-diff-result-matched-spans d)) '("root"))
  (check-equal? (sort (map span-name (trace-diff-result-added-in-b d)) string<?) '("new" "query"))
  (check-equal? (sort (map span-name (trace-diff-result-removed-in-b d)) string<?) '("old" "query")))

(test-case "Repeated siblings pair by stable start and zero baseline has no ratio"
  (define (fixture tid changed?)
    (list (make-span #:trace-id tid #:span-id "0000000000000001" #:name "root"
                     #:service-name "web" #:start-time 0 #:end-time 100)
          (make-span #:trace-id tid #:span-id "0000000000000002" #:parent-id "0000000000000001"
                     #:name "step" #:service-name "worker" #:start-time 10 #:end-time (if changed? 15 10))
          (make-span #:trace-id tid #:span-id "0000000000000003" #:parent-id "0000000000000001"
                     #:name "step" #:service-name "worker" #:start-time 20 #:end-time (if changed? 40 30))))
  (define xs (fixture (make-trace-id) #f))
  (define ys (fixture (make-trace-id) #t))
  (define d (diff-traces (make-trace xs) (make-trace (reverse ys))))
  (define steps (filter (lambda (s) (string=? (span-diff-operation s) "step"))
                        (trace-diff-result-matched-spans d)))
  (check-equal? (map span-diff-duration-a steps) '(0 10))
  (check-equal? (map span-diff-duration-b steps) '(5 20))
  (check-false (span-diff-ratio (first steps)))
  (check-equal? (span-diff-ratio (second steps)) 2.0))

(test-case "Trace diff exposes missing parent context and rejects ambiguous forests"
  (define tid (make-trace-id))
  (define (mk id parent kind)
    (make-span #:trace-id tid #:span-id id #:parent-id parent #:kind kind
               #:name "same" #:service-name "svc" #:start-time 0 #:end-time 1))
  (define root (mk "0000000000000001" #f 'server))
  (define orphan (mk "0000000000000002" "0000000000000009" 'server))
  (define child (mk "0000000000000003" "0000000000000002" 'client))
  (define d (diff-traces (make-trace (list root orphan child)) (make-trace (list child orphan root))))
  (check-equal? (length (trace-diff-result-matched-spans d)) 1)
  (check-equal? (map span-span-id (trace-diff-result-added-in-b d))
                '("0000000000000002" "0000000000000003"))
  (check-equal? (map span-span-id (trace-diff-result-removed-in-b d))
                '("0000000000000002" "0000000000000003"))
  (check-exn #rx"duplicate span IDs"
             (lambda () (diff-traces (make-trace (list root root)) (make-trace (list root)))))
  (define c1 (mk "0000000000000004" "0000000000000005" 'internal))
  (define c2 (mk "0000000000000005" "0000000000000004" 'internal))
  (check-exn #rx"cyclic parent"
             (lambda () (diff-traces (make-trace (list root c1 c2)) (make-trace (list root)))))
  (define other-kind (mk "0000000000000006" #f 'client))
  (define kind-diff (diff-traces (make-trace (list root)) (make-trace (list other-kind))))
  (check-equal? (length (trace-diff-result-matched-spans kind-diff)) 0)
  (check-equal? (length (trace-diff-result-added-in-b kind-diff)) 1)
  (check-equal? (length (trace-diff-result-removed-in-b kind-diff)) 1))

(test-case "Contextual report rejects quadratic path expansion without weakening compact diff"
  (define tid (make-trace-id))
  (define (sid i) (number->string (+ 1000000000000000 i)))
  (define spans
    (for/list ([i (in-range 500)])
      (make-span #:trace-id tid #:span-id (sid i)
                 #:parent-id (and (> i 0) (sid (sub1 i)))
                 #:name "operation" #:service-name "worker"
                 #:start-time i #:end-time (+ i 1))))
  (define tr (make-trace spans))
  (check-equal? (length (trace-diff-result-matched-spans (diff-traces tr tr))) 500)
  (check-exn #rx"context expansion exceeds report limit"
             (lambda () (diff-traces/report tr tr))))
