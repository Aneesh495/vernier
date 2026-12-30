#lang racket/base

;;; tests/unit/test_sketches.rkt
;;; Unit test suite for DDSketch quantiles, histograms, reservoir sampling,
;;; HyperLogLog cardinality estimation, and Bloom filters.

(require rackunit
         "../../vernier/sketch/quantile.rkt"
         "../../vernier/sketch/histogram.rkt"
         "../../vernier/sketch/reservoir.rkt"
         "../../vernier/sketch/hll.rkt"
         "../../vernier/sketch/bloom.rkt")

(test-case "DDSketch quantile estimation accuracy"
  (define sk (make-dd-sketch 0.01)) ;; 1% relative error bound
  ;; Insert values 1 to 1000
  (define populated
    (for/fold ([s sk]) ([i (in-range 1 1001)])
      (dd-sketch-insert s (* i 1.0))))
  
  (check-equal? (dd-sketch-count populated) 1000)
  (check-equal? (dd-sketch-min populated) 1.0)
  (check-equal? (dd-sketch-max populated) 1000.0)
  
  ;; Median (p50): expected ~500
  (define p50 (dd-sketch-quantile populated 0.5))
  (check-true (< (abs (- p50 500.0)) 20.0) "p50 must be within 1% relative error")
  
  ;; p99: expected ~990
  (define p99 (dd-sketch-quantile populated 0.99))
  (check-true (< (abs (- p99 990.0)) 25.0) "p99 must be within 1% relative error")
  
  ;; Merge test
  (define sk1 (for/fold ([s (make-dd-sketch 0.01)]) ([i (in-range 1 501)]) (dd-sketch-insert s (* i 1.0))))
  (define sk2 (for/fold ([s (make-dd-sketch 0.01)]) ([i (in-range 501 1001)]) (dd-sketch-insert s (* i 1.0))))
  (define merged (dd-sketch-merge sk1 sk2))
  (check-equal? (dd-sketch-count merged) 1000)
  (check-true (< (abs (- (dd-sketch-quantile merged 0.5) 500.0)) 20.0)))

(test-case "Histogram and distribution statistics"
  (define h (make-latency-histogram))
  (define populated-h
    (for/fold ([hist h]) ([val (list 5000.0 15000.0 500000.0 2000000.0 12000000.0)])
      (histogram-insert hist val)))
  
  (check-equal? (latency-histogram-total-count populated-h) 5)
  (check-true (> (histogram-mean populated-h) 0))
  (check-true (> (histogram-stddev populated-h) 0))
  (check-equal? (length (histogram-cdf populated-h)) 13)
  (check-equal? (length (histogram-pdf populated-h)) 13))

(test-case "Exponentially decaying reservoir sampling"
  (define res (make-decaying-reservoir 50 0.015 1000))
  (define filled-res
    (for/fold ([r res]) ([i (in-range 200)])
      (reservoir-insert r (format "item-~a" i) (+ 1000 i))))
  
  (check-equal? (reservoir-size filled-res) 50)
  (define snap (reservoir-snapshot filled-res))
  (check-equal? (length snap) 50))

(test-case "Decaying reservoir retains the lowest weighted arrival priorities"
  (define (with-same-draw res value timestamp)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed 123)
      (reservoir-insert res value timestamp)))
  (define start (make-decaying-reservoir 2 0.02 1000))
  (define oldest (with-same-draw start 'oldest 1000))
  (define full (with-same-draw oldest 'middle 1100))
  (define updated (with-same-draw full 'newest 1200))
  (define ignored (with-same-draw updated 'very-old 900))
  (check-equal? (reservoir-snapshot updated) '(newest middle))
  (check-equal? (reservoir-snapshot ignored) '(newest middle))
  (check-equal? (decaying-reservoir-count ignored) 4)
  (check-equal? (reservoir-size ignored) 2))

(test-case "HyperLogLog cardinality estimation"
  (define hll (make-hyperloglog 10)) ;; 1024 registers
  (define populated-hll
    (for/fold ([h hll]) ([i (in-range 5000)])
      (hll-insert h (format "user-uuid-~a" i))))
  
  (define est-card (hll-cardinality populated-hll))
  ;; Within 5% error margin
  (check-true (< (abs (- est-card 5000)) 250)
              (format "HLL estimate (~a) should be close to 5000" est-card)))

(test-case "Bloom filter membership testing"
  (define bf (make-bloom-filter 500 0.01))
  (define populated-bf
    (for/fold ([b bf]) ([i (in-range 500)])
      (bloom-insert b (format "key:~a" i))))
  
  ;; No false negatives
  (for ([i (in-range 500)])
    (check-true (bloom-contains? populated-bf (format "key:~a" i))))
  
  ;; Low false positive rate on absent keys
  (define false-positives
    (for/sum ([i (in-range 500 1500)])
      (if (bloom-contains? populated-bf (format "absent-key:~a" i)) 1 0)))
  
  (check-true (< false-positives 30)
              (format "False positive count (~a/1000) must adhere to theoretical bound" false-positives)))

(test-case "Histogram population variance preserves representable dispersion at high offsets"
  (define origin 4503599627370496.0)
  (for ([xs (list (list origin (+ origin 1.0) (+ origin 2.0))
                  (list (+ origin 2.0) origin (+ origin 1.0))
                  '(0.0 1.0 2.0))])
    (define h (for/fold ([h (make-latency-histogram)]) ([x xs]) (histogram-insert h x)))
    (check-= (histogram-variance h) (/ 2.0 3.0) 1e-12)
    (check-= (histogram-stddev h) (sqrt (/ 2.0 3.0)) 1e-12)
    (check-equal? (latency-histogram-total-count h) 3)))

(test-case "Histogram rejects non-finite moment inputs"
  (for ([x (list +inf.0 -inf.0 +nan.0)])
    (check-exn exn:fail:contract? (lambda () (histogram-insert (make-latency-histogram) x)))))

(test-case "DDSketch shared rank sweep preserves repeated scalar queries"
  (define qs '(0.99 0.0 0.50 0.01 1.0 0.50 0.90 1/3 0.75))
  (for ([alpha '(0.01 0.001 0.05)])
    (for ([n '(0 1 7 64 257)])
      (define sk
        (for/fold ([s (make-dd-sketch alpha)]) ([i (in-range n)])
          (dd-sketch-insert s (if (= (modulo i 7) 0) 0.0
                                   (+ 1.0 (modulo (* i 37) 997))))))
      (check-equal? (dd-sketch-quantiles sk qs)
                    (map (lambda (q) (dd-sketch-quantile sk q)) qs))
      (check-equal? (dd-sketch-quantiles sk (reverse qs))
                    (reverse (dd-sketch-quantiles sk qs)))
      (check-equal? (dd-sketch-quantiles sk '()) '()))))

(test-case "DDSketch representative honors relative error at lower bucket boundaries"
  (for* ([alpha '(0.01 0.1 0.25)]
         [x '(1.0 1.000001 1.01 2.0 10.0 0.125 0.03125 1024.0)])
    (define sk (dd-sketch-insert (make-dd-sketch alpha) x))
    (define scalar (dd-sketch-quantile sk 0.5))
    (check-true (<= (/ (abs (- scalar x)) x) (+ alpha 1e-12))
                (format "alpha=~a x=~a representative=~a" alpha x scalar))
    (check-equal? (dd-sketch-quantiles sk '(0.5)) (list scalar))))

(test-case "DDSketch refuses incompatible bucket layouts even at nearly equal alpha"
  (define a (dd-sketch-insert (make-dd-sketch 0.01) 1000000.0))
  (define b (dd-sketch-insert (make-dd-sketch 0.0100005) 1000000.0))
  (check-exn exn:fail? (lambda () (dd-sketch-merge a b)))
  (check-equal? (dd-sketch-count (dd-sketch-merge a a)) 2))
