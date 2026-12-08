#lang racket/base
;; Preview a canonical substitution trace:
;;   racket racket/trace.rkt <lang> "<setup definitions>" "<expression>"
(require racket/string "stepper.rkt")
(define args (current-command-line-arguments))
(define-values (steps msg) (trace-steps (vector-ref args 0) (vector-ref args 1) (vector-ref args 2)))
(for ([s steps] [i (in-naturals)])
  (printf "~a ~a\n" (if (zero? i) "  " "=>") (string-join (map (lambda (d) (show-datum #f d)) s) "\n   ")))
(when msg (printf "(error: ~a)\n" msg))
(printf "~a steps\n" (sub1 (length steps)))
