#lang racket/base
;; Load each existing top-level test module with its original working
;; directory, then explicitly propagate the shared RackUnit failure log.
(require rackunit/log)
(define args (current-command-line-arguments))
(unless (= (vector-length args) 1)
  (error 'run-rackunit "expected one test module path"))
(dynamic-require (path->complete-path (vector-ref args 0)) #f)
(test-log #:display? #t #:exit? #t)
