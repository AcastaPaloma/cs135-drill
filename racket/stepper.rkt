#lang racket/base
;; CS135-style substitution stepper + trace grader.
;; Rules follow the F26 slides: L01 (built-ins), L02 (rules 0-2, constants), L03 (cond, and/or),
;; L16 (local: rename to x_N and lift), L17 (ISL+: function name => lambda, then substitute).
(require racket/list racket/string racket/match racket/port racket/sandbox racket/math)
(provide trace-steps grade-trace check-step-question show-datum)

(define LANGS (hash "bsl" "htdp/bsl" "bsl+" "htdp/bsl+" "isl" "htdp/isl" "isl+" "htdp/isl+"))
(define MAX-STEPS 200)

(define (read-all s)
  (with-input-from-string s
    (lambda ()
      (parameterize ([read-decimal-as-inexact #f])
        (let loop ([acc '()])
          (define d (read))
          (if (eof-object? d) (reverse acc) (loop (cons d acc))))))))

;; ------------------------------------------------------------------ environment
(struct st (lang abbrev? lam? consts funs structs ev [counter #:mutable]) #:transparent)
(struct step-error (msg))

(define (make-sandbox lang setup)
  (parameterize ([sandbox-output 'string] [sandbox-error-output 'string]
                 [sandbox-eval-limits '(4 256)] [sandbox-memory-limit 512]
                 [sandbox-init-hook
                  (lambda ()
                    (define rt 'htdp/bsl/runtime)
                    ((dynamic-require rt 'configure/settings)
                     ((dynamic-require rt 'sl-runtime-settings)
                      'print 'mixed-fraction #f #f #f #t (not (equal? lang "bsl")) #f #t)))])
    (make-module-evaluator (string-append "#lang " (hash-ref LANGS lang) "\n" setup))))

(define (render ev v)
  (call-in-sandbox-context
   ev (lambda ()
        (define o (open-output-string))
        ((dynamic-require 'htdp/bsl/runtime 'sl-render-value/format) v o 'infinity)
        (string-trim (get-output-string o)))))

(define BUILTIN-CONSTS '(pi e))
(define (builtin-name? s) (memq s '(+ - * / = < > <= >= abs add1 sub1 sqr sqrt expt max min quotient remainder modulo
                                      floor ceiling round exact->inexact inexact->exact even? odd? zero? positive? negative?
                                      number? integer? string? symbol? boolean? char? list? cons? empty? cons first rest
                                      second third fourth fifth list length append reverse member? not equal? eq?
                                      string-append string-length substring string=? string<? string>? string->list list->string
                                      string-upcase string-downcase symbol=? symbol->string string->symbol number->string
                                      char-upcase char-downcase char=? char<? char-alphabetic? char-numeric? char-whitespace?
                                      map filter foldr foldl build-list andmap ormap apply sort gcd lcm sin cos tan exp log
                                      identity string->number list-ref memq posn? make-posn posn-x posn-y integer->char char->integer
                                      exact? inexact? range string-ref)))

;; ------------------------------------------------------------------ values
(define (bool? d) (memq d '(true false)))
(define (lambda-form? d) (and (pair? d) (memq (car d) '(lambda λ)) (pair? (cdr d))))
(define (struct-ctor st d)
  (and (pair? d) (symbol? (car d))
       (let ([s (symbol->string (car d))])
         (and (string-prefix? s "make-")
              (let ([n (string->symbol (substring s 5))])
                (and (hash-ref (st-structs st) n #f) n))))))
(define (list-value? st d)
  (or (eq? d 'empty)
      (and (pair? d) (eq? (car d) 'list) (st-abbrev? st) (andmap (lambda (x) (value? st x)) (cdr d)))
      (and (pair? d) (eq? (car d) 'cons) (= (length d) 3) (not (st-abbrev? st))
           (value? st (cadr d)) (list-value? st (caddr d)))))
(define (value? st d)
  (cond [(number? d) #t] [(string? d) #t] [(char? d) #t]
        [(bool? d) #t] [(eq? d 'empty) #t]
        [(and (pair? d) (eq? (car d) 'quote)) #t]
        [(list-value? st d) #t]
        [(struct-ctor st d) (andmap (lambda (x) (value? st x)) (cdr d))]
        [(lambda-form? d) #t]
        [(and (symbol? d) (st-lam? st) (builtin-name? d) (not (hash-ref (st-consts st) d #f))) #t]
        [else #f]))

;; list values <-> racket lists of element datums
(define (list-elems st d)
  (cond [(eq? d 'empty) '()]
        [(and (pair? d) (eq? (car d) 'list)) (cdr d)]
        [(and (pair? d) (eq? (car d) 'cons)) (cons (cadr d) (list-elems st (caddr d)))]
        [else #f]))
(define (make-list-datum st elems)
  (cond [(null? elems) 'empty]
        [(st-abbrev? st) (cons 'list elems)]
        [else (list 'cons (car elems) (make-list-datum st (cdr elems)))]))

;; ------------------------------------------------------------------ substitution
(define (def-name d) (match d [`(define (,f . ,_) ,_) f] [`(define ,x ,_) x]))
(define (subst e m)
  (cond
    [(hash-empty? m) e]
    [(symbol? e) (hash-ref m e e)]
    [(not (pair? e)) e]
    [else
     (match e
       [`(quote ,_) e]
       [`(,(and lam (or 'lambda 'λ)) ,ps ,body)
        (list lam ps (subst body (for/fold ([m m]) ([p ps]) (hash-remove m p))))]
       [`(local ,defs ,body)
        (define m2 (for/fold ([m m]) ([d defs]) (hash-remove m (def-name d))))
        (list 'local (map (lambda (d) (subst-def d m2)) defs) (subst body m2))]
       [`(cond . ,clauses)
        (cons 'cond (map (lambda (c) (map (lambda (x) (if (eq? x 'else) x (subst x m))) c)) clauses))]
       [_ (map (lambda (x) (subst x m)) e)])]))
(define (subst-def d m)
  (match d
    [`(define (,f . ,ps) ,body) `(define (,f . ,ps) ,(subst body (for/fold ([m m]) ([p ps]) (hash-remove m p))))]
    [`(define ,x ,rhs) `(define ,x ,(subst rhs m))]))

;; ------------------------------------------------------------------ one step
;; reduce : st datum -> (values datum lifted-defs)   raises step-error
(define (err fmt . xs) (raise (step-error (apply format fmt xs))))

(define (builtin-apply st op args)
  (define elems (and (pair? args) (list-elems st (car args))))
  (define (fld-access)
    (define s (symbol->string op))
    (for/or ([(n fs) (st-structs st)])
      (define pre (string-append (symbol->string n) "-"))
      (cond [(and (string-prefix? s pre) (memq (string->symbol (substring s (string-length pre))) fs))
             (define a (car args))
             (unless (eq? (struct-ctor st a) n) (err "~a: expects a ~a, given ~a" op n (show-datum st a)))
             (list-ref (cdr a) (index-of fs (string->symbol (substring s (string-length pre)))))]
            [(equal? s (string-append (symbol->string n) "?"))
             (if (eq? (struct-ctor st (car args)) n) 'true 'false)]
            [else #f])))
  (cond
    [(and (memq op '(first second third fourth rest)) elems)
     (define k (case op [(first rest) 0] [(second) 1] [(third) 2] [(fourth) 3]))
     (when (<= (length elems) k) (err "~a: list is too short" op))
     (if (eq? op 'rest) (make-list-datum st (cdr elems)) (list-ref elems k))]
    [(and (eq? op 'cons) (= (length args) 2) (list-elems st (cadr args)))
     (make-list-datum st (cons (car args) (list-elems st (cadr args))))]
    [(and (memq op '(empty? cons?)) (= (length args) 1) elems)
     (if (eq? (null? elems) (eq? op 'empty?)) 'true 'false)]
    [(and (pair? args) (= (length args) 1) (fld-access)) => values]
    [else
     (define r
       (with-handlers ([exn:fail:resource? (lambda (e) (err "timed out"))]
                       [exn? (lambda (e) (err "~a" (regexp-replace* #rx"^[^ ]*eval:[0-9]+:[0-9]+: |\n.*$" (exn-message e) "")))])
         (render (st-ev st) ((st-ev st) (datum->eval st (cons op args))))))
     (define ds (read-all r))
     (unless (= 1 (length ds)) (err "cannot represent result ~a" r))
     (car ds)]))

;; turn a stepper datum into something the sandbox can evaluate
(define (datum->eval st d)
  (cond [(symbol? d) d]
        [(pair? d) (match d
                     [`(quote ,_) d]
                     [_ (map (lambda (x) (datum->eval st x)) d)])]
        [else d]))

(define (reduce st e)
  (define (in-place make sub)
    (define-values (sub2 lifted) (reduce st sub))
    (values (make sub2) lifted))
  (cond
    [(symbol? e)
     (cond [(hash-ref (st-consts st) e #f) => (lambda (v) (values v '()))]
           [(and (st-lam? st) (hash-ref (st-funs st) e #f))
            => (lambda (f) (values `(lambda ,(car f) ,(cdr f)) '()))]
           [(memq e BUILTIN-CONSTS) (values (builtin-apply st 'identity (list e)) '())]
           [(hash-ref (st-funs st) e #f) (err "~a: expected a function call, but there is no open parenthesis before this function" e)]
           [else (err "~a: this variable is not defined" e)])]
    [(not (pair? e)) (err "cannot step ~a" e)]
    [else
     (match e
       [`(cond) (err "cond: all question results were false")]
       [`(cond [else ,a] . ,_) (values a '())]
       [`(cond [,q ,a] . ,rest)
        (cond [(eq? q 'true) (values a '())]
              [(eq? q 'false) (if (null? rest) (err "cond: all question results were false") (values (cons 'cond rest) '()))]
              [(value? st q) (err "cond: question result is not true or false: ~a" (show-datum st q))]
              [else (in-place (lambda (q2) `(cond [,q2 ,a] . ,rest)) q)])]
       [`(if ,c ,a ,b)
        (cond [(eq? c 'true) (values a '())] [(eq? c 'false) (values b '())]
              [(value? st c) (err "if: question result is not true or false")]
              [else (in-place (lambda (c2) `(if ,c2 ,a ,b)) c)])]
       [`(,(and op (or 'and 'or)) . ,args)
        (define stop (if (eq? op 'and) 'false 'true))
        (let loop ([pre '()] [xs args])
          (cond [(null? xs) (values (if (eq? op 'and) 'true 'false) '())]
                [(eq? (car xs) stop) (values stop '())]
                [(bool? (car xs)) (loop (cons (car xs) pre) (cdr xs))]
                [(value? st (car xs)) (err "~a: question result is not true or false: ~a" op (show-datum st (car xs)))]
                [else (in-place (lambda (x2) `(,op ,@(reverse pre) ,x2 ,@(cdr xs))) (car xs))]))]
       [`(local ,defs ,body)
        (define k (st-counter st))
        (set-st-counter! st (add1 k))
        (define m (for/hash ([d defs]) (values (def-name d) (string->symbol (format "~a_~a" (def-name d) k)))))
        (define defs2 (for/list ([d defs])
                        (match (subst-def d m)
                          [`(define (,f . ,ps) ,b) `(define (,(hash-ref m (def-name d)) . ,ps) ,b)]
                          [`(define ,x ,rhs) `(define ,(hash-ref m x) ,rhs)])))
        (values (subst body m) defs2)]
       [`(quote ,_) (err "cannot step a quoted value")]
       [`(,(or 'lambda 'λ) . ,_) (err "cannot step a lambda")]
       [`(,op . ,args)
        (cond
          [(and (not (value? st op)) (or (pair? op) (and (st-lam? st) (hash-ref (st-funs st) op #f))
                                         (and (symbol? op) (hash-ref (st-consts st) op #f))))
           (in-place (lambda (op2) (cons op2 args)) op)]
          [else
           (define idx (index-where args (lambda (a) (not (value? st a)))))
           (cond
             [idx (in-place (lambda (a2) (cons op (append (take args idx) (list a2) (drop args (add1 idx))))) (list-ref args idx))]
             [(lambda-form? op)
              (define ps (cadr op))
              (unless (= (length ps) (length args))
                (err "function expects ~a arguments, given ~a" (length ps) (length args)))
              (values (subst (caddr op) (for/hash ([p ps] [a args]) (values p a))) '())]
             [(and (symbol? op) (hash-ref (st-funs st) op #f))
              => (lambda (f)
                   (unless (= (length (car f)) (length args))
                     (err "~a: expects ~a arguments, but found ~a" op (length (car f)) (length args)))
                   (values (subst (cdr f) (for/hash ([p (car f)] [a args]) (values p a))) '()))]
             [(symbol? op) (values (builtin-apply st op args) '())]
             [else (err "not a function: ~a" (show-datum st op))])])])]))

;; ------------------------------------------------------------------ program state
;; state = (list pending-defs expr);  pending defs are evaluated before expr
(define (register! st d)
  (match d
    [`(define (,f . ,ps) ,body) (hash-set! (st-funs st) f (cons ps body)) (sandbox-def! st d)]
    [`(define ,x ,rhs)
     (if (lambda-form? rhs)
         (begin (hash-set! (st-funs st) x (cons (cadr rhs) (caddr rhs))) (hash-set! (st-consts st) x #f))
         (hash-set! (st-consts st) x rhs))
     (sandbox-def! st d)]))
(define (sandbox-def! st d)
  (with-handlers ([exn? void]) ((st-ev st) (datum->eval st d))))
(define (def-done? st d)
  (match d [`(define (,_ . ,_) ,_) #t] [`(define ,_ ,rhs) (value? st rhs)]))

(define (show-state st defs e) (append defs (list e)))

;; trace-steps : lang setup-string expr-string -> (values (listof (listof datum)) error-msg-or-#f)
(define (trace-steps lang setup expr-str)
  (define ev (make-sandbox lang setup))
  (define st0 (st lang (not (equal? lang "bsl")) (equal? lang "isl+")
                  (make-hasheq) (make-hasheq) (make-hasheq '((posn . (x y)))) ev 0))
  ;; load setup definitions
  (for ([d (read-all setup)])
    (match d
      [`(define-struct ,n ,fs) (hash-set! (st-structs st0) n fs)]
      [`(define (,f . ,ps) ,body) (register! st0 d)]
      [`(define ,x ,rhs)
       (define v (if (or (value? st0 rhs)) rhs (car (read-all (render ev (ev x))))))
       (register! st0 `(define ,x ,v))]
      [_ (void)]))
  (define e0 (car (read-all expr-str)))
  (let loop ([defs '()] [e e0] [acc (list (list e0))] [n 0])
    (cond
      [(> n MAX-STEPS) (values (reverse acc) "too many steps")]
      [(and (null? defs) (value? st0 e)) (values (reverse acc) #f)]
      [else
       (define r
         (with-handlers ([step-error? (lambda (x) x)])
           (cond
             [(pair? defs)
              (define d (car defs))
              (define-values (rhs2 lifted) (reduce st0 (caddr d)))
              (list (append lifted (list `(define ,(cadr d) ,rhs2)) (cdr defs)) e)]
             [else
              (define-values (e2 lifted) (reduce st0 e))
              (list lifted e2)])))
       (cond
         [(step-error? r) (values (reverse (cons (list 'error) acc)) (step-error-msg r))]
         [else
          (define defs2 (car r))
          (define shown (show-state st0 defs2 (cadr r)))
          ;; register finished defs (in order) and drop them from pending
          (define pending
            (let drop ([ds defs2])
              (cond [(null? ds) '()]
                    [(def-done? st0 (car ds)) (register! st0 (car ds)) (drop (cdr ds))]
                    [else ds])))
          (loop pending (cadr r) (cons shown acc) (add1 n))])])))

;; ------------------------------------------------------------------ printing
(define (show-datum st d) (show d (if st (st-abbrev? st) #t)))
(define (show d [abbrev? #t])
  (define (s x) (show x abbrev?))
  (cond
    [(string? d) (format "~s" d)]
    [(char? d) (format "~s" d)]
    [(and (number? d) (inexact? d)) (format "#i~a" d)]
    [(number? d) (number->string d)]
    [(symbol? d) (symbol->string d)]
    [(null? d) "()"]
    [(pair? d)
     (match d
       [`(quote ,x) (string-append "'" (s x))]
       [`(cond . ,cls)
        (string-append "(cond " (string-join (map (lambda (c) (string-append "[" (string-join (map s c) " ") "]")) cls) " ") ")")]
       [`(local ,defs ,body)
        (string-append "(local [" (string-join (map s defs) " ") "] " (s body) ")")]
       [_ (string-append "(" (string-join (map s d) " ") ")")])]
    [else (format "~a" d)]))

;; ------------------------------------------------------------------ grading
(define (norm d)
  (cond
    [(eq? d #t) 'true] [(eq? d #f) 'false] [(null? d) 'empty]
    [(and (number? d) (inexact? d)) (/ (round (* d 1e6)) 1e6)]
    [(symbol? d)
     (define s (symbol->string d))
     (cond [(regexp-match #rx"^(.+_)[0-9]+$" s) => (lambda (m) (string->symbol (cadr m)))]
           [(equal? s "λ") 'lambda]
           [else d])]
    [(and (pair? d) (eq? (car d) 'quote) (pair? (cdr d)) (or (pair? (cadr d)) (null? (cadr d))))
     ;; '(a (b 1)) == (list 'a (list 'b 1))
     (let unq ([v (cadr d)])
       (cond [(null? v) 'empty]
             [(pair? v) (cons 'list (map unq v))]
             [(symbol? v) (list 'quote (norm v))]
             [else (norm v)]))]
    [(pair? d)
     (define x (map norm d))
     (match x
       [`(cons ,a empty) `(list ,a)]
       [`(cons ,a (list . ,r)) `(list ,a . ,r)]
       [`(list) 'empty]
       [_ x])]
    [else d]))
(define (norm-state forms)
  ;; ignore finished definitions; keep pending ones + expression
  (define ds (map norm forms))
  (filter (lambda (f)
            (not (match f
                   [`(define (,_ . ,_) ,_) #t]
                   [`(define ,_ ,rhs) (or (number? rhs) (string? rhs) (memq rhs '(true false empty))
                                          (and (pair? rhs) (symbol? (car rhs))
                                               (regexp-match? #rx"^(quote|lambda|list|make-.*)$" (symbol->string (car rhs)))))]
                   [_ #f])))
          ds))
(define (dedupe xs)
  (let loop ([xs xs] [acc '()])
    (cond [(null? xs) (reverse acc)]
          [(and (pair? acc) (equal? (car xs) (car acc))) (loop (cdr xs) acc)]
          [else (loop (cdr xs) (cons (car xs) acc))])))

;; split student text into steps on lines starting with => or ⇒
(define (split-steps text)
  (define t (regexp-replace* #rx"⇒" text "=>"))
  (define parts (regexp-split #rx"(^|\n)[ \t]*=>" t))
  (filter (lambda (p) (not (string=? (string-trim p) ""))) (map string-trim parts)))

;; grade-trace : spec text -> hasheq
(define (grade-trace lang setup expr text)
  (define-values (steps msg) (trace-steps lang setup expr))
  (define canon-strs (for/list ([f steps]) (string-join (map (lambda (d) (show d (not (equal? lang "bsl")))) f) "\n")))
  ;; keep raw canonical states (for display) next to their normalized form (for comparing)
  (define canon-pairs
    (let loop ([xs (map (lambda (f) (cons (norm-state f) f)) steps)] [acc '()])
      (cond [(null? xs) (reverse acc)]
            [(and (pair? acc) (equal? (car (car xs)) (car (car acc)))) (loop (cdr xs) acc)]
            [else (loop (cdr xs) (cons (car xs) acc))])))
  (define canon (map car canon-pairs))
  (define (raw-display k)
    (define raw (cdr (list-ref canon-pairs k)))
    (define kept (filter (lambda (f) (not (and (pair? f) (eq? (car f) 'define)
                                               (null? (norm-state (list f))))))
                         raw))
    (string-join (map (lambda (d) (show d (not (equal? lang "bsl")))) (if (null? kept) raw kept)) "\n"))
  (define user-raw
    (for/list ([p (split-steps text)])
      (with-handlers ([exn? (lambda (e) (list 'unreadable p))])
        (if (regexp-match? #rx"^(?i:error)" p) '(error) (read-all p)))))
  (define user (dedupe (map (lambda (u) (if (eq? (car u) 'unreadable) u (norm-state u))) user-raw)))
  (define user* (if (and (pair? user) (pair? canon) (equal? (car user) (car canon))) (cdr user) user))
  (define want (cdr canon))
  (define n-right
    (let loop ([u user*] [w want] [k 0])
      (if (and (pair? u) (pair? w) (equal? (car u) (car w))) (loop (cdr u) (cdr w) (add1 k)) k)))
  (define pass (and (= n-right (length want)) (= (length user*) (length want))))
  (hasheq 'ok #t 'pass pass 'passed n-right 'total (length want)
          'steps canon-strs 'error (or msg #f)
          'firstWrong (if pass #f
                          (hasheq 'index (add1 n-right)
                                  'expected (if (< n-right (length want))
                                                (raw-display (add1 n-right))
                                                "(nothing — you have extra steps)")
                                  'got (if (< n-right (length user*))
                                           (let ([u (list-ref user* n-right)])
                                             (if (eq? (car u) 'unreadable) (format "unreadable: ~a" (cadr u))
                                                 (string-join (map show u) "\n")))
                                           "(missing)")))))

;; check-step-question : question-hash -> #f or error string
(define (check-step-question q)
  (define lang (hash-ref q 'lang "bsl"))
  (define-values (steps msg) (trace-steps lang (hash-ref q 'setup "") (hash-ref q 'expr)))
  (cond [(and msg (not (hash-ref q 'expectError #f))) (format "stepper error: ~a" msg)]
        [(< (length steps) 3) "fewer than 2 steps"]
        [(> (length steps) 40) (format "~a steps is too long" (length steps))]
        [else #f]))
