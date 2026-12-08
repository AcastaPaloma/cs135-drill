#lang racket/base
;; Verify question bank files:  racket check-bank.rkt [file.json ...]   (default: all of ../bank)
;; Every code question's solution must pass all of its tests; every predict
;; question's expression must evaluate (its computed value is printed with -v).
(require racket/list racket/string racket/path racket/file json "grader.rkt" "stepper.rkt")

(define here (let-values ([(d _n _b) (split-path (path->complete-path (find-system-path 'run-file)))]) d))
(define args (vector->list (current-command-line-arguments)))
(define verbose? (member "-v" args))
(define files
  (let ([fs (filter (lambda (a) (not (string-prefix? a "-"))) args)])
    (if (null? fs)
        (sort (map path->string
                   (filter (lambda (p) (regexp-match? #rx"[.]json$" (path->string p)))
                           (directory-list (build-path (current-directory) "bank") #:build? #t)))
              string<?)
        fs)))

(define seen (make-hash))
(define total 0)
(define bad 0)
(define (fail! id fmt . xs)
  (set! bad (add1 bad))
  (printf "  FAIL ~a: ~a\n" id (apply format fmt xs)))

(define TYPES '("code" "predict" "mcq" "text" "step"))
(define LANGS '("bsl" "bsl+" "isl" "isl+"))

(for ([f files])
  (define data (with-handlers ([exn? (lambda (e) (printf "~a: JSON ERROR ~a\n" f (exn-message e)) #f)])
                 (call-with-input-file f read-json)))
  (when data
    (define qs (if (hash? data) (hash-ref data 'questions '()) data))
    (printf "~a: ~a questions\n" f (length qs))
    (for ([q qs])
      (set! total (add1 total))
      (define id (hash-ref q 'id "?"))
      (define type (hash-ref q 'type "code"))
      (define lang (hash-ref q 'lang "isl+"))
      (when (hash-ref seen id #f) (fail! id "duplicate id (also in ~a)" (hash-ref seen id)))
      (hash-set! seen id f)
      (for ([k '(id lecture type prompt)])
        (unless (hash-has-key? q k) (fail! id "missing field ~a" k)))
      (unless (member type TYPES) (fail! id "bad type ~a" type))
      (unless (member lang LANGS) (fail! id "bad lang ~a" lang))
      (with-handlers ([exn? (lambda (e) (fail! id "checker crashed: ~a" (exn-message e)))])
        (case type
          [("code")
           (define tests (hash-ref q 'tests '()))
           (when (< (length tests) 3) (fail! id "only ~a tests" (length tests)))
           (unless (hash-ref q 'solution #f) (fail! id "no solution"))
           (define r (grade (hash-set q 'code (hash-ref q 'solution ""))))
           (cond [(not (hash-ref r 'ok)) (fail! id "solution does not load: ~a" (hash-ref r 'error))]
                 [(< (hash-ref r 'passed) (hash-ref r 'total))
                  (for ([t (hash-ref r 'results)] #:unless (hash-ref t 'pass))
                    (fail! id "~a => ~a, expected ~a ~a" (hash-ref t 'expr) (hash-ref t 'actual "?")
                           (hash-ref t 'expected "?") (hash-ref t 'error "")))]
                 [(regexp-match? #rx"failed|[Ff]ailure|[Ee]rror" (hash-ref r 'output ""))
                  (fail! id "solution's own output shows a problem: ~a" (hash-ref r 'output))]
                 [verbose? (printf "  ok ~a (~a tests)\n" id (hash-ref r 'total))])]
          [("predict")
           (define r (grade (hash-set q 'code "error")))
           (cond [(not (hash-ref r 'ok)) (fail! id "~a" (hash-ref r 'error))]
                 [(equal? (hash-ref r 'expected) "timeout") (fail! id "expression times out")]
                 [else
                  (define got (hash-ref r 'expected))
                  (define stored (hash-ref q 'answer #f))
                  (when (and stored (not (equal? stored got))
                             (not (and (string-prefix? got "error") (equal? stored "error"))))
                    (fail! id "stored answer ~s but evaluates to ~s" stored got))
                  (when verbose? (printf "  ok ~a => ~a\n" id got))])]
          [("mcq")
           (define cs (hash-ref q 'choices '()))
           (define a (hash-ref q 'answer -1))
           (unless (and (exact-integer? a) (< -1 a (length cs))) (fail! id "answer index ~a out of range" a))]
          [("text")
           (when (null? (hash-ref q 'accept '())) (fail! id "no accepted answers"))]
          [("step")
           (define r (check-step-question q))
           (when r (fail! id "~a" r))])))))

(printf "\n~a questions checked, ~a problems\n" total bad)
(exit (if (zero? bad) 0 1))
