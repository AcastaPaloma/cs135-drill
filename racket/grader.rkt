#lang racket/base
;; Grading core: runs student-language code in a sandbox and checks it.
(require racket/sandbox racket/string racket/list racket/port racket/math racket/match racket/set)
(provide grade lang-ok? read-all)

(define LANGS (hash "bsl" "htdp/bsl" "bsl+" "htdp/bsl+" "isl" "htdp/isl" "isl+" "htdp/isl+"))
(define (lang-ok? l) (hash-has-key? LANGS l))

(define (read-all s)
  (with-input-from-string s
    (lambda ()
      (parameterize ([read-accept-reader #f] [read-decimal-as-inexact #f])
        (let loop ([acc '()])
          (define d (read))
          (if (eof-object? d) (reverse acc) (loop (cons d acc))))))))
(define (read-one s)
  (define ds (read-all s))
  (unless (= (length ds) 1) (error 'grader "expected exactly one expression in: ~a" s))
  (car ds))

;; ---------- evaluator ----------
(define (init-hook abbrev?)
  (lambda ()
    (define rt 'htdp/bsl/runtime)
    (define mk (dynamic-require rt 'sl-runtime-settings))
    ;; printing-style fraction sharing newlines tracing true/false/empty abbrev fn-syntax fn-instead-of-lambda
    ((dynamic-require rt 'configure/settings)
     (mk 'print 'mixed-fraction #f #f #f #t abbrev? #f #t))))

(define (make-ev lang code)
  (parameterize ([sandbox-output 'string]
                 [sandbox-error-output 'string]
                 [sandbox-eval-limits '(4 256)]
                 [sandbox-memory-limit 512]
                 [sandbox-init-hook (init-hook (not (equal? lang "bsl")))])
    (make-module-evaluator (string-append "#lang " (hash-ref LANGS lang) "\n" code))))

(define (render ev v)
  (call-in-sandbox-context
   ev
   (lambda ()
     (define o (open-output-string))
     ((dynamic-require 'htdp/bsl/runtime 'sl-render-value/format) v o 'infinity)
     (string-trim (get-output-string o)))))

(define (run-user-checks ev)
  (with-handlers ([(lambda (e) #t) (lambda (e) (void))])
    (call-in-sandbox-context
     ev
     (lambda ()
       (define to ((dynamic-require 'test-engine/test-engine 'current-test-object)))
       (unless (null? ((dynamic-require 'test-engine/test-engine 'test-object-tests) to))
         ((dynamic-require 'test-engine/test-engine 'run-tests!))
         ((dynamic-require 'test-engine/syntax 'test-display-results!)))))))

;; ---------- messages ----------
(define (clean-msg msg line-offset)
  ;; drop "eval:3:0: " / "program:3:0: " prefixes, fix line numbers, drop trailing "in:" noise
  (let* ([m (regexp-replace* #rx"(^|\n)[^ \n]*eval:[0-9]+:[0-9]+: " msg "\\1")]
         [m (regexp-replace* #rx"(string|program)?::[0-9]+: " m "")]
         [m (regexp-replace* #rx"\n  in: [^\n]*" m "")]
         [m (regexp-replace* #rx"\n  location\\.\\.\\.:(\n   [^\n]*)*" m "")]
         [m (regexp-replace* #rx"\n  context\\.\\.\\.:(\n   [^\n]*)*" m "")]
         [m (regexp-replace*
             #rx"(program|string|#<string>|[^ \n]*\\.rkt)?:([0-9]+):([0-9]+)"
             m
             (lambda (all _f l c)
               (format "line ~a:~a" (max 1 (- (string->number l) line-offset)) c)))])
    (string-trim m)))

(define (exn->msg e off)
  (cond [(exn:fail:resource? e) "Timed out (infinite recursion?) or used too much memory."]
        [(exn? e) (clean-msg (exn-message e) off)]
        [else (format "~a" e)]))

;; a datum -> value. A bare string handed to a sandbox evaluator is treated as program
;; text, so string literals are returned directly.
(define (ev-datum ev d)
  (if (string? d) (string->immutable-string d) (ev d)))

;; ---------- comparison ----------
(define (close? a b tol)
  (cond [(and (number? a) (number? b))
         (if (or (inexact? a) (inexact? b))
             (and (real? a) (real? b) (<= (abs (- a b)) (max tol (* tol (abs b)))))
             (= a b))]
        [(and (pair? a) (pair? b)) (and (close? (car a) (car b) tol) (close? (cdr a) (cdr b) tol))]
        [(and (struct? a) (struct? b))
         (close? (vector->list (struct->vector a)) (vector->list (struct->vector b)) tol)]
        [(and (string? a) (string? b)) (string=? a b)]
        [else (equal? a b)]))

;; ---------- grading ----------
;; spec: hasheq with keys type lang code preamble tests expr setup within
(define (grade spec)
  (define type (hash-ref spec 'type "code"))
  (define lang (hash-ref spec 'lang "isl+"))
  (cond [(not (lang-ok? lang)) (hasheq 'ok #f 'error (format "unknown language ~a" lang))]
        [(equal? type "predict") (grade-predict spec lang)]
        [else (grade-code spec lang)]))

(define (count-lines s) (length (regexp-match* #rx"\n" s)))

(define (grade-code spec lang)
  (define pre (hash-ref spec 'preamble ""))
  (define pre* (if (string=? pre "") "" (string-append pre "\n")))
  (define code (hash-ref spec 'code ""))
  (define tests (hash-ref spec 'tests '()))
  (define tol (hash-ref spec 'within 1e-6))
  (define off (+ 1 (count-lines pre*)))
  (define-values (ev load-err)
    (with-handlers ([(lambda (e) #t) (lambda (e) (values #f (exn->msg e off)))])
      (values (make-ev lang (string-append pre* code)) #f)))
  (cond
    [load-err
     (hasheq 'ok #f 'error load-err 'output "" 'results '() 'passed 0 'total (length tests))]
    [else
     (run-user-checks ev)
     (define results
       (for/list ([t tests])
         (define expr (first t))
         (define want (second t))
         (with-handlers ([(lambda (e) #t)
                          (lambda (e) (hasheq 'expr expr 'pass #f 'error (exn->msg e off)
                                              'expected (if (equal? want "!error") "an error" want)))])
           (cond
             [(equal? want "!error")
              (define r (with-handlers ([exn:fail:resource? (lambda (e) (raise e))]
                                        [exn? (lambda (e) 'raised)])
                          (ev-datum ev (read-one expr))))
              (if (eq? r 'raised)
                  (hasheq 'expr expr 'pass #t 'actual "error" 'expected "an error")
                  (hasheq 'expr expr 'pass #f 'actual (render ev r) 'expected "an error"))]
             [else
              (define e (ev-datum ev (read-one want)))
              (define a (ev-datum ev (read-one expr)))
              (hasheq 'expr expr 'pass (close? a e tol)
                      'actual (render ev a) 'expected (render ev e))]))))
     (define style (style-problems spec code))
     (define out (get-output ev))
     (define err (get-error-output ev))
     (kill-evaluator ev)
     (hasheq 'ok #t
             'output (clean-msg (string-append out err) off)
             'results (append results
                              (for/list ([p style]) (hasheq 'expr "rule check" 'pass #f 'error p 'expected "")))
             'passed (count (lambda (r) (hash-ref r 'pass)) results)
             'total (+ (length results) (length style)))]))

;; ---------- rule checks: forbid / require / noRecursion ----------
(define (symbols-in d)
  (cond [(symbol? d) (list d)]
        [(pair? d) (append (symbols-in (car d)) (symbols-in (cdr d)))]
        [else '()]))
(define (style-problems spec code)
  (define ds (with-handlers ([exn? (lambda (e) '())]) (read-all code)))
  (define syms (symbols-in ds))
  (append
   (for/list ([f (hash-ref spec 'forbid '())] #:when (memq (string->symbol f) syms))
     (format "You may not use ~a here." f))
   (for/list ([f (hash-ref spec 'require '())] #:unless (memq (string->symbol f) syms))
     (format "You must use ~a here." f))
   (if (hash-ref spec 'noRecursion #f)
       (for/list ([f (recursive-functions ds)])
         (format "No explicit recursion allowed (~a is recursive)." f))
       '())
   (if (hash-ref spec 'noSelfCall #f)
       (for/list ([d (fun-defs ds)]
                  #:when (memq (car d) (free-syms (caddr d) (if (list? (cadr d)) (cadr d) '()))))
         (format "~a may not apply itself." (car d)))
       '())))

;; every function defined anywhere (top level or inside local): (list name params body)
(define (fun-defs d)
  (cond [(pair? d)
         (append (match d
                   [`(define (,f . ,ps) . ,body) #:when (symbol? f) (list (list f ps body))]
                   [`(define ,f (,(or 'lambda 'λ) ,ps . ,body)) #:when (symbol? f) (list (list f ps body))]
                   [_ '()])
                 (if (list? d) (append-map fun-defs d) '()))]
        [else '()]))
;; free identifiers, respecting lambda / define / local binders
(define (free-syms d bound)
  (cond [(symbol? d) (if (memq d bound) '() (list d))]
        [(not (pair? d)) '()]
        [else
         (match d
           [`(quote ,_) '()]
           [`(,(or 'lambda 'λ) ,ps . ,body) (free-syms body (append (if (list? ps) ps '()) bound))]
           [`(define (,f . ,ps) . ,body) (free-syms body (append (if (list? ps) ps '()) bound))]
           [`(local ,defs . ,body)
            (define names (filter symbol? (for/list ([x (if (list? defs) defs '())])
                                            (match x [`(define (,f . ,_) . ,_) f] [`(define ,v . ,_) v] [_ #f]))))
            (free-syms (cons defs body) (append names bound))]
           [_ (if (list? d) (append-map (lambda (x) (free-syms x bound)) d)
                  (append (free-syms (car d) bound) (free-syms (cdr d) bound)))])]))
;; names that can reach themselves in the call graph (direct, local or mutual recursion)
(define (recursive-functions ds)
  (define defs (fun-defs ds))
  (define names (list->seteq (map car defs)))
  (define calls (make-hasheq))
  (for ([d defs])
    (define ps (let ([p (cadr d)]) (if (list? p) p '())))
    (hash-update! calls (car d)
                  (lambda (s) (set-union s (set-intersect names (list->seteq (free-syms (caddr d) ps)))))
                  (seteq)))
  (for/list ([f (remove-duplicates (map car defs))]
             #:when (let loop ([todo (set->list (hash-ref calls f (seteq)))] [seen (seteq)])
                      (cond [(null? todo) #f]
                            [(eq? (car todo) f) #t]
                            [(set-member? seen (car todo)) (loop (cdr todo) seen)]
                            [else (loop (append (cdr todo) (set->list (hash-ref calls (car todo) (seteq))))
                                        (set-add seen (car todo)))])))
    f))

;; predict: value of (setup + expr) vs value of the student's answer expression.
(define (grade-predict spec lang)
  (define setup (hash-ref spec 'setup ""))
  (define expr (hash-ref spec 'expr))
  (define answer (string-trim (hash-ref spec 'code "")))
  (define off (+ 1 (count-lines setup)))
  (define ev
    (with-handlers ([(lambda (e) #t) (lambda (e) e)])
      (make-ev lang setup)))
  (cond
    [(exn? ev) (hasheq 'ok #f 'error (string-append "setup failed: " (exn->msg ev off)))]
    [else
     (define-values (want want-str want-err)
       (with-handlers ([exn:fail:resource? (lambda (e) (values #f "timeout" #t))]
                       [exn? (lambda (e) (values #f (string-append "error: " (exn->msg e off)) #t))])
         (define v (ev-datum ev (read-one expr)))
         (values v (render ev v) #f)))
     (define result
       (cond
         [(string=? answer "")
          (hasheq 'ok #t 'pass #f 'expected want-str 'actual "(no answer)")]
         [(regexp-match? #rx"^(?i:error)$" answer)
          (hasheq 'ok #t 'pass want-err 'expected want-str 'actual "error")]
         [want-err
          (hasheq 'ok #t 'pass #f 'expected want-str 'actual answer)]
         [else
          (with-handlers ([(lambda (e) #t)
                           (lambda (e) (hasheq 'ok #t 'pass #f 'expected want-str
                                               'actual (string-append "your answer errors: " (exn->msg e 0))))])
            (define a (ev-datum ev (read-one answer)))
            (hasheq 'ok #t 'pass (close? a want 1e-9) 'expected want-str 'actual (render ev a)))]))
     (kill-evaluator ev)
     (hash-set* result 'passed (if (hash-ref result 'pass) 1 0) 'total 1)]))
